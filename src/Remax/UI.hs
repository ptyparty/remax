{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- The review screen: the whole working file on screen, hunks decorated in
-- place by a live diff against the base, a collapsible tray of hunks
-- grouped by file, helix-flavored modal editing directly in the buffer,
-- and per-line verdicts recorded to the store as you go. Filesystem
-- events reload files and refresh the change set while the tool runs.
module Remax.UI
  ( runReview
  ) where

import Brick qualified as Brick
import Brick.BChan qualified as BChan
import Control.Concurrent qualified as Concurrent
import Control.Monad qualified as Monad
import Control.Monad.IO.Class qualified as MonadIO
import Control.Monad.State qualified as State
import Data.IORef qualified as IORef
import Data.Int qualified as DataInt
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Time.Clock qualified as Clock
import Database.SQLite.Simple qualified as SQLite
import Graphics.Vty qualified as V
import Graphics.Vty.CrossPlatform qualified as VtyPlatform
import Remax.Clipboard qualified as Clipboard
import Remax.Config qualified as Config
import Remax.Context qualified as Context
import Remax.Conversation qualified as Conv
import Remax.Git qualified as Git
import Remax.GitHub qualified as GitHub
import Remax.Remote qualified as Remote
import Remax.Store qualified as Store
import Remax.Theme qualified as Theme
import Remax.TreeSitter qualified as TS
import Remax.UI.Action.Agent qualified as AgentAction
import Remax.UI.Action.Go qualified as GoAction
import Remax.UI.Action.Pull qualified as PullAction
import Remax.UI.Core.Attrs qualified as Attrs
import Remax.UI.Core.Tour qualified as Tour
import Remax.UI.Core.Types qualified as Types
import Remax.UI.Core.Verdict qualified as Verdict
import Remax.UI.Draw qualified as Draw
import Remax.UI.Events qualified as Events
import Remax.UI.Model.Load qualified as Load
import Remax.UI.Model.Nav qualified as Nav
import Remax.UI.Model.Watch qualified as Watch
import Remax.UI.Model.Work qualified as WorkModel
import Remax.UnixSocket qualified as UnixSocket
import Remax.Vi qualified as Vi
import System.Environment qualified as Env
import System.IO qualified as SysIO
import System.Timeout qualified as Timeout

data Startup = Startup
  { suConn :: SQLite.Connection
  , suVerdicts :: Map.Map T.Text Store.Verdict
  , suImportance :: Map.Map T.Text Store.Importance
  , suHighlighters :: TS.HighlighterTable
  , suThreads :: Map.Map T.Text [Store.Post]
  , suWork :: Conv.OwnWork
  , suNow :: Clock.UTCTime
  , suNoteGroups :: Map.Map T.Text T.Text
  , suTour :: [Store.TourStep]
  , suConfig :: Config.Config
  , suRebase :: Maybe Git.RebaseStatus
  , suBranch :: Maybe T.Text
  , suHead :: Maybe (T.Text, T.Text)
  , suPassId :: DataInt.Int64
  , suTheme :: Maybe Theme.HelixTheme
  , suTitleHost :: Types.TitleHost
  , suChan :: BChan.BChan Types.REvent
  , suJobs :: IORef.IORef Int
  , suSettleBeat :: IORef.IORef Int
  , suSlots :: Concurrent.QSem
  , suOriginal :: FilePath
  }

runReview :: Git.ReviewMode -> Maybe GitHub.PullMeta -> FilePath -> [FilePath] -> Maybe FilePath -> IO ()
runReview mode pullMeta root roots story = do
  startup <- loadStartup mode root
  let
    chan = suChan startup
  final <- Remote.withListener (agentRequest chan) $ \remote -> Context.withListener (contextHandlers chan) $ \context -> Watch.withWatcher $ \mgr watchMode -> do
    dirWatch <- Watch.installWatches mgr chan root watchMode
    -- probed once: doing it per yank would be a process spawn a keystroke
    clip <- Clipboard.discoverClipboard
    -- and read once on the way in, so whatever was already on the
    -- clipboard counts as seen. Without this the first paste of a
    -- session would treat months-old clipboard contents as newer than
    -- the line you just cut, and `dd p` would not put the line back.
    alreadyThere <- Clipboard.readClipboard clip
    let
      st0 = initialState startup mode pullMeta root roots story watchMode dirWatch clip alreadyThere (listenerNotice remote context)
    startBeats chan
    vty <- buildVty
    Brick.customMain vty buildVty (Just chan) app (parkAtStart (Tour.installTour (suTour startup) st0))
  Monad.unless (T.null (Types.stTitle final)) clearTitle
  Store.finishPass (suConn startup) (Types.stPassId final)
  printSummary final

listenerNotice :: UnixSocket.Listener -> UnixSocket.Listener -> Maybe T.Text
listenerNotice remote context =
  let
    off what listener =
      case listener of
        UnixSocket.Skipped refusal -> Just ("\9888 " <> what <> " is off: " <> UnixSocket.renderRefusal refusal)
        UnixSocket.Listening -> Nothing
        UnixSocket.NotAsked -> Nothing
  in
    case Maybe.catMaybes [off "remax do" remote, off "komux context" context] of
      [] -> Nothing
      notices -> Just (T.intercalate " \183 " notices)

agentRequest :: BChan.BChan Types.REvent -> Remote.Request -> IO Remote.Reply
agentRequest chan request = do
  box <- Concurrent.newEmptyMVar
  BChan.writeBChan chan (Types.FromAgent request (Monad.void . Concurrent.tryPutMVar box))
  got <- Timeout.timeout agentAnswerUs (Concurrent.takeMVar box)
  pure (Maybe.fromMaybe (Remote.Refused "the session did not answer in time; it may still run the command once it has loaded") got)

agentAnswerUs :: Int
agentAnswerUs = 30000000

contextHandlers :: BChan.BChan Types.REvent -> Context.Handlers
contextHandlers chan =
  Context.Handlers
    { Context.handlersContext = contextRequest chan
    , Context.handlersKeys = keysRequest chan
    }

keysRequest :: BChan.BChan Types.REvent -> IO [Context.KeyGroup]
keysRequest chan = do
  box <- Concurrent.newEmptyMVar
  BChan.writeBChan chan (Types.KeysAsked (Monad.void . Concurrent.tryPutMVar box))
  got <- Timeout.timeout contextAnswerUs (Concurrent.takeMVar box)
  pure (Maybe.fromMaybe [] got)

contextRequest :: BChan.BChan Types.REvent -> IO Context.Answer
contextRequest chan = do
  box <- Concurrent.newEmptyMVar
  BChan.writeBChan chan (Types.ContextAsked (Monad.void . Concurrent.tryPutMVar box))
  got <- Timeout.timeout contextAnswerUs (Concurrent.takeMVar box)
  pure (Maybe.fromMaybe (Context.NoContext "remax is busy; try again in a moment") got)

contextAnswerUs :: Int
contextAnswerUs = 800000

loadStartup :: Git.ReviewMode -> FilePath -> IO Startup
loadStartup mode root = do
  conn <- Store.openStore
  -- a session killed with a note popup open leaves the marker behind;
  -- starting one is as good a moment as any to say it is not being
  -- written any more
  Store.setComposing conn (T.pack root) False
  verdicts <- Store.loadVerdicts conn (T.pack root)
  importance0 <- Store.loadImportance conn (T.pack root)
  hls <- TS.initHighlighters
  threads0 <- Store.loadThreads conn (T.pack root)
  work0 <- WorkModel.loadFor conn root mode
  now0 <- Clock.getCurrentTime
  noteGroups0 <- Store.loadNoteGroups conn (T.pack root)
  cfg <- Config.loadConfig
  rebase0 <- Git.rebaseStatus root
  Tour.recordView conn root (Types.rebaseEffMode rebase0 mode)
  tour0 <- Tour.loadTourFor conn root (Types.rebaseEffMode rebase0 mode)
  (branch0, head0) <- Git.subjectPlace (Types.rebaseEffMode rebase0 mode) root
  passId <- Store.beginPass conn (T.pack root) (Git.modeLabel mode)
  theme <- Theme.loadTheme (Config.cfgTheme cfg)
  komuxPane <- Env.lookupEnv "KOMUX_PANE_ID"
  chan <- BChan.newBChan 64
  jobs <- IORef.newIORef (0 :: Int)
  settleBeat <- IORef.newIORef (0 :: Int)
  slots <- Concurrent.newQSem 2
  original <- fmap T.unpack (Store.originalOf conn (T.pack root))
  pure
    Startup
      { suConn = conn
      , suVerdicts = verdicts
      , suImportance = importance0
      , suHighlighters = hls
      , suThreads = threads0
      , suWork = work0
      , suNow = now0
      , suNoteGroups = noteGroups0
      , suTour = tour0
      , suConfig = cfg
      , suRebase = rebase0
      , suBranch = branch0
      , suHead = head0
      , suPassId = passId
      , suTheme = theme
      , suTitleHost = maybe Types.HostHidesTitle (const Types.HostShowsTitle) komuxPane
      , suChan = chan
      , suJobs = jobs
      , suSettleBeat = settleBeat
      , suSlots = slots
      , suOriginal = original
      }

treeModeOf :: Git.ReviewMode -> Git.ReviewMode
treeModeOf mode =
  case Git.subjectOf mode of
    Git.WorkingTree -> mode
    _ -> Git.VsRef "HEAD"

initialState ::
  Startup ->
  Git.ReviewMode ->
  Maybe GitHub.PullMeta ->
  FilePath ->
  [FilePath] ->
  Maybe FilePath ->
  Types.WatchMode ->
  Watch.DirWatch ->
  Clipboard.Clipboard ->
  Maybe T.Text ->
  Maybe T.Text ->
  Types.St
initialState startup mode pullMeta root roots story watchMode dirWatch clip alreadyThere listening =
  Types.St
    { Types.stFiles = []
    , Types.stCurF = 0
    , Types.stCurH = 0
    , Types.stVerdicts = suVerdicts startup
    , Types.stMsg = startMessage watchMode listening
    , Types.stRoot = root
    , Types.stMode = mode
    , Types.stTreeMode = treeModeOf mode
    , Types.stConn = suConn startup
    , Types.stPassId = suPassId startup
    , Types.stCounts = Map.empty
    , Types.stPunch = []
    , Types.stTray = Config.cfgTray (suConfig startup) == Config.TrayOpen
    , Types.stSoftWrap = Config.cfgSoftWrap (suConfig startup)
    , Types.stLastGit = 0
    , Types.stLastRefPoll = 0
    , Types.stGitQueued = False
    , Types.stChan = suChan startup
    , Types.stWatch = Watch.dirWatchFollow dirWatch
    , Types.stPrompt = Nothing
    , Types.stLastSearch = ""
    , Types.stBorder = Attrs.borderFill (suTheme startup)
    , Types.stAttrs = Attrs.mkAttrMap (suTheme startup)
    , Types.stHls = suHighlighters startup
    , Types.stWalk = Types.WalkPending
    , Types.stImportance = suImportance startup
    , Types.stImportanceFloor = Types.AnyImportance
    , Types.stFileScope = Git.VisibleFiles
    , Types.stRebase = suRebase startup
    , Types.stWritten = Set.empty
    , Types.stLastMarked = []
    , Types.stLastRows = []
    , Types.stOpened = Set.empty
    , Types.stPicker = Nothing
    , Types.stLastSelector = Nothing
    , Types.stTraySeen = (0, 0)
    , Types.stTitleHost = suTitleHost startup
    , Types.stTitle = ""
    , Types.stNotePopup = Nothing
    , Types.stThreads = suThreads startup
    , Types.stWork = suWork startup
    , Types.stBand = Nothing
    , Types.stFoldFlipped = Set.empty
    , Types.stOpenDetails = Set.empty
    , Types.stOpenCommits = Set.empty
    , Types.stConfirm = Nothing
    , Types.stCiting = Nothing
    , Types.stZPending = False
    , Types.stReacting = Nothing
    , Types.stSubmit = Nothing
    , Types.stSending = Nothing
    , Types.stInbox = Nothing
    , Types.stTourOverview = Nothing
    , Types.stTourPlay = Nothing
    , Types.stFollow = Types.FollowEdits
    , Types.stAgentHeld = Nothing
    , Types.stClaudeLine = Nothing
    , Types.stSpotlight = Nothing
    , Types.stPullView = fmap (const Types.emptyPullView) pullMeta
    , Types.stNow = suNow startup
    , Types.stConversations = Conv.conversations Conv.emptyRemote (suWork startup)
    , Types.stOutdated = Map.empty
    , Types.stTour = suTour startup
    , Types.stTourKeys = Map.empty
    , Types.stTourMarks = Map.empty
    , Types.stTourLast = Nothing
    , Types.stTourToStart = Nothing
    , Types.stNoteGroups = suNoteGroups startup
    , Types.stSpace = False
    , Types.stConfig = suConfig startup
    , Types.stCmdFiles = []
    , Types.stCmdDirs = []
    , Types.stCmdRefs = []
    , Types.stPromptCycle = Nothing
    , Types.stEmacsPrefix = Nothing
    , Types.stIdleGo = False
    , Types.stComposing = Nothing
    , Types.stAttending = ([], [])
    , Types.stThrob = 0
    , Types.stSettling = Map.empty
    , Types.stSettleFile = Nothing
    , Types.stBusy = []
    , Types.stRepoInfo = Map.empty
    , Types.stCountedVerdicts = suVerdicts startup
    , Types.stCountedThreads = suThreads startup
    , Types.stHighlighting = Nothing
    , Types.stFindingUses = Nothing
    , Types.stJobs = suJobs startup
    , Types.stSettleBeat = suSettleBeat startup
    , Types.stWorkSlots = suSlots startup
    , Types.stEpoch = 0
    , Types.stReloading = Map.empty
    , Types.stRefreshing = False
    , Types.stLoadedOnce = False
    , Types.stGeneratedOut = 0
    , Types.stListenerNotice = listening
    , Types.stVi = Vi.viIdle
    , Types.stSearchDir = 1
    , Types.stHeldMove = Types.NotHeld
    , Types.stPullMeta = pullMeta
    , Types.stPullPoll = Types.noPullPoll
    , Types.stBaseAt = Nothing
    , Types.stPullLocal = Nothing
    , Types.stAltFile = Nothing
    , Types.stAnchor = Nothing
    , Types.stGrepNav = Nothing
    , Types.stInfoPopup = Nothing
    , Types.stKill = T.empty
    , Types.stClip = clip
    , Types.stClipSent = Maybe.fromMaybe T.empty alreadyThere
    , Types.stWatchMode = watchMode
    , Types.stBranch = suBranch startup
    , Types.stHead = suHead startup
    , Types.stTree = Nothing
    , Types.stHelp = False
    , Types.stRoots = if suOriginal startup `elem` roots then roots else suOriginal startup : roots
    , Types.stWorktrees = if suOriginal startup == root then [] else [root]
    , Types.stStory = story
    , Types.stPlaces = Map.empty
    }

startMessage :: Types.WatchMode -> Maybe T.Text -> T.Text
startMessage watchMode listening =
  let
    watching = if watchMode == Types.PollingWatch then Just Watch.watchPollWarning else Nothing
  in
    case Maybe.catMaybes [watching, listening] of
      [] -> "loading\8230"
      said -> T.intercalate " \183 " said

parkAtStart :: Types.St -> Types.St
parkAtStart st0 =
  case Verdict.firstUnrespondedOrPending st0 of
    Just (f, h) ->
      let
        parked = Nav.park f h st0
      in
        parked
          { Types.stAnchor =
              fmap (\fv -> Types.anchorAt fv (Types.stCurH parked)) (Types.currentFileMay parked)
          }
    Nothing -> st0

startBeats :: BChan.BChan Types.REvent -> IO ()
startBeats chan = do
  -- the first frame paints with plain tokens; this tick colorizes
  -- the file on screen immediately after, off the startup path
  Monad.void (BChan.writeBChanNonBlocking chan Types.Tick)
  Monad.void (BChan.writeBChanNonBlocking chan Types.GitStateChanged)
  -- Who is waiting on this review, asked for on a beat.
  --
  -- The beat is the animation's as well as the question's, so it runs
  -- quickly while somebody is there and slowly while nobody is: an
  -- empty directory read every second and a half is not worth a
  -- watcher, and a session with no agent on it should not be waking up
  -- to redraw something that is not on screen.
  Monad.void . Concurrent.forkIO . Monad.forever $ do
    seen@(waiting, working) <- Store.presenceNow
    Monad.void (BChan.writeBChanNonBlocking chan (Types.Attending seen))
    Concurrent.threadDelay
      (if null waiting && null working then 1500000 else 420000)

-- terminfo often claims only 256 colors even when the terminal
-- speaks 24-bit; trust COLORTERM the way helix does, or theme
-- colors get rounded to the nearest palette entry
buildVty :: IO V.Vty
buildVty = do
  full <- wantsFullColor
  let
    shiftEnter = V.EvKey V.KEnter [V.MShift]
    keyed = V.defaultConfig {V.configInputMap = [(Nothing, "\ESC[13;2u", shiftEnter), (Nothing, "\ESC[27;2;13~", shiftEnter)]}
    vtyCfg =
      if full
        then keyed {V.configPreferredColorMode = Just V.FullColor}
        else keyed
  VtyPlatform.mkVty vtyCfg

-- Whether to ask vty for 24-bit color.
--
-- COLORTERM alone is too thin a thread: it is a convention each shell
-- and multiplexer has to remember to pass along, and one that does not
-- (switching to a shell that manages its environment differently is
-- enough) drops the whole UI into palette mode. That is not a subtle
-- degradation — a popup's #151515 surface rounds to #5f5f5f, a mid-grey,
-- and the theme stops being the theme.
--
-- So ask the terminal as well. These emulators are all unconditionally
-- 24-bit, and a "-direct" terminfo entry says so by definition.
wantsFullColor :: IO Bool
wantsFullColor = do
  colorterm <- Env.lookupEnv "COLORTERM"
  term <- Env.lookupEnv "TERM"
  let
    saysColorterm = case colorterm of
      Just v -> v `elem` ["truecolor", "24bit"]
      Nothing -> False
    saysTerm = case term of
      Nothing -> False
      Just t ->
        t `elem` trueColorTerms
          || "-direct" `List.isSuffixOf` t
  pure (saysColorterm || saysTerm)

trueColorTerms :: [String]
trueColorTerms =
  [ "xterm-kitty"
  , "xterm-ghostty"
  , "wezterm"
  , "alacritty"
  , "foot"
  , "foot-extra"
  , "contour"
  , "rio"
  ]

clearTitle :: IO ()
clearTitle = do
  SysIO.putStr "\ESC]2;\a"
  SysIO.hFlush SysIO.stdout

printSummary :: Types.St -> IO ()
printSummary st = do
  let
    count v = Map.findWithDefault 0 v (Types.stCounts st)
  putStrLn
    ( "This pass: "
        ++ show (count Store.Reviewed)
        ++ " reviewed, "
        ++ show (count Store.Flagged)
        ++ " flagged, "
        ++ show (count Store.Questioned)
        ++ " questioned."
    )
  Monad.forM_ (reverse (Types.stPunch st)) $ \(path, line, v) ->
    putStrLn ("  " ++ T.unpack (Store.verdictText v) ++ ": " ++ path ++ ":" ++ show line)

app :: Brick.App Types.St Types.REvent Types.Name
app =
  Brick.App
    { Brick.appDraw = Draw.draw
    , Brick.appChooseCursor = Brick.showFirstCursor
    , Brick.appHandleEvent =
        \ev ->
          GoAction.dropSpotlightOnEsc ev
            >> Events.handleEvent ev
            >> Verdict.recountIfChanged
            >> Load.ensureCurrentHighlighted
            >> Events.reanchorBody
            >> Events.syncComposing
            >> Events.syncTitle
            >> Events.rememberSelector
            >> Events.noteTrayView
            >> AgentAction.afterEvent ev
            >> GoAction.dropStaleSpotlight
    , Brick.appStartEvent = do
        vty <- Brick.getVtyHandle
        let
          out = V.outputIface vty
        Monad.when (V.supportsMode out V.BracketedPaste) $
          MonadIO.liftIO (V.setMode out V.BracketedPaste True)
        Monad.when (V.supportsMode out V.Mouse) $
          MonadIO.liftIO (V.setMode out V.Mouse True)
        Monad.when (V.supportsMode out V.Hyperlink) $
          MonadIO.liftIO (V.setMode out V.Hyperlink True)
        seeded <- State.gets Types.stPullMeta
        Monad.when (Maybe.isNothing seeded) PullAction.refreshPullMeta
        PullAction.pollPullNow
        Events.syncTitle
    , Brick.appAttrMap = Types.stAttrs
    }

-- Drawing ------------------------------------------------------------------------

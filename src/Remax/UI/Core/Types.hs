{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

module Remax.UI.Core.Types
  ( WatchMode (..)
  , TitleHost (..)
  , FollowMode (..)
  , ClaudeLine (..)
  , AgentPlace (..)
  , AgentHeld (..)
  , Spotlight (..)
  , Name (..)
  , REvent (..)
  , Prompt (..)
  , PickerMode (..)
  , EditEntry (..)
  , RangePicker (..)
  , UsesPicker (..)
  , UsesHit (..)
  , UsesExtent (..)
  , LineMark (..)
  , RangeFacts (..)
  , RangeCheck (..)
  , CommitWalk (..)
  , pullCommitWalk
  , openPullState
  , Picker (..)
  , Selector (..)
  , NotePopup (..)
  , RepoPlace (..)
  , WalkFilter (..)
  , TourMark (..)
  , TourToStart (..)
  , Anchor (..)
  , anchorAt
  , anchorHunkIn
  , walkCycle
  , walkLabel
  , nextWalkFilter
  , ImportanceFloor (..)
  , importanceFloorCycle
  , importanceFloorLabel
  , nextImportanceFloor
  , PopupPurpose (..)
  , NotePlan (..)
  , NoteChoice (..)
  , WorkPopup (..)
  , WorkAction (..)
  , AgentRemark (..)
  , remarkVerdict
  , LogView (..)
  , WorkOrigin (..)
  , Band (..)
  , Outdated (..)
  , Confirm (..)
  , CitePicker (..)
  , ReactionPicker (..)
  , SubmitDialog (..)
  , PullView (..)
  , emptyPullView
  , Stop (..)
  , SubmitFocus (..)
  , Inbox (..)
  , InboxFocus (..)
  , TourOverview (..)
  , TourStop (..)
  , TourPlay (..)
  , PlayPace (..)
  , EventChoice (..)
  , AmendTarget (..)
  , MarkUndo (..)
  , FileView (..)
  , bufferNewLines
  , untouchedDeletion
  , OldToks (..)
  , St (..)
  , repoText
  , noteRetention
  , titleCrumb
  , currentFile
  , currentFileMay
  , currentBand
  , setBand
  , overBand
  , setStop
  , rebaseEffMode
  , effectiveMode
  , effectiveScreenLines
  , FlagRule (..)
  , flagRule
  , rebaseShown
  , whenWritable
  , settleLevel
  , readOnlyMsg
  , fileDir
  , clampH
  , safeIdx
  , tshow
  , generatedNotice
  , showHelp
  , quitKeys
  , promptKeys
  , TrayEntry (..)
  , Remark (..)
  , NoteLine (..)
  , GuideLine (..)
  , searchSigil
  , HeldMove (..)
  , PostMark (..)
  , setMsg
  , showPullView
  , hidePullView
  , Chord (..)
  , readChord
  , cancelKeyText
  , TreeMode (..)
  , TreeView (..)
  , TreeOp (..)
  , FileAction (..)
  , PollFlight (..)
  , PullPoll (..)
  , noPullPoll
  ) where

import Brick qualified as Brick
import Brick.BChan qualified as BChan
import Control.Concurrent qualified as Concurrent
import Control.Monad.State qualified as State
import Data.IORef qualified as IORef
import Data.Int qualified as DataInt
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Time.Clock qualified as Clock
import Database.SQLite.Simple qualified as SQLite
import Graphics.Vty qualified as V
import Remax.Clipboard qualified as Clipboard
import Remax.Config qualified as Config
import Remax.Context qualified as Context
import Remax.Conversation qualified as Conv
import Remax.DiffModel qualified as DiffModel
import Remax.Git qualified as Git
import Remax.GitHub qualified as GitHub
import Remax.Highlight qualified as Highlight
import Remax.LineRange qualified as LineRange
import Remax.Modal qualified as Modal
import Remax.NoteArchive qualified as NoteArchive
import Remax.PullPoll qualified as PullPoll
import Remax.Remote qualified as Remote
import Remax.Store qualified as Store
import Remax.Submit qualified as Submit
import Remax.Tree qualified as Tree
import Remax.TreeSitter qualified as TS
import Remax.Vi qualified as Vi
import System.FilePath ((</>))
import System.FilePath qualified as FilePath

data Name = BodyVP | TrayVP | PullVP | PopupLogVP | TheCursor
  deriving (Eq, Ord, Show)

-- FileChangedOnDisk carries an absolute path: the watcher callback is
-- created once and outlives any number of :repo switches, so it cannot
-- know which root to make a path relative to. The handler, which does
-- know, relativizes on arrival.
data WatchMode = NativeWatch | PollingWatch
  deriving (Eq, Show)

data TitleHost = HostShowsTitle | HostHidesTitle
  deriving (Eq)

data FollowMode = FollowOff | FollowEdits
  deriving (Eq)

data ClaudeLine
  = ClaudeRan T.Text T.Text AgentPlace
  | ClaudeOffers T.Text

data AgentPlace = AgentPlace
  { apPath :: Maybe FilePath
  , apCursor :: Maybe (Int, Int)
  }
  deriving (Eq)

data AgentHeld = AgentHeld
  { ahRoot :: FilePath
  , ahCommand :: T.Text
  }

data Spotlight = Spotlight
  { spRoot :: FilePath
  , spPath :: FilePath
  , spLines :: LineRange.Lines
  , spText :: [T.Text]
  }

data REvent
  = FileChangedOnDisk FilePath
  | GitStateChanged
  | StoreChanged
  | -- repositories an agent is waiting on and working on, and a beat
    -- to animate by
    Attending ([T.Text], [T.Text])
  | Tick
  | Pulse
  | Settle
  | JobDone T.Text (Brick.EventM Name St ())
  | FromJob (Brick.EventM Name St ())
  | FromAgent Remote.Request (Remote.Reply -> IO ())
  | ContextAsked (Context.Answer -> IO ())
  | KeysAsked ([Context.KeyGroup] -> IO ())

-- The one-line prompt at the bottom of the screen: / search or : command.
data Prompt = SearchPrompt T.Text | CmdPrompt T.Text | PathPrompt T.Text T.Text (T.Text -> Brick.EventM Name St ())

-- The finder overlay: fuzzy file picking, or project-wide grep. Each
-- display row is aligned with a jump target (file, and a 1-based line
-- for grep hits; 0 = just open the file).
data PickerMode = PickFiles | PickGrep | PickBase | PickBranch | PickRef | PickCommit | PickParent T.Text | PickRepo | PickPull | PickTour | PickRange RangePicker | PickUses UsesPicker | PickWorktree EditEntry

data EditEntry = EditEntry
  { eePull :: Git.PullRequest
  , eeCommit :: Maybe T.Text
  , eeThen :: Brick.EventM Name St ()
  }

data UsesPicker = UsesPicker
  { upName :: T.Text
  , upHits :: [UsesHit]
  , upExtent :: UsesExtent
  }

data UsesExtent = UsesComplete | UsesCapped

data UsesHit = UsesHit
  { uhRow :: T.Text
  , uhAnchor :: Anchor
  , uhLine :: LineMark
  }

data LineMark = LineMark
  { lmKey :: T.Text
  , lmSpan :: Maybe (Int, Int)
  }

data RangePicker = RangePicker
  { rpPull :: Git.PullRequest
  , rpHead :: T.Text
  , rpBase :: Maybe T.Text
  , rpCurrent :: Maybe T.Text
  , rpNow :: Clock.UTCTime
  , rpFacts :: RangeFacts
  }

data RangeFacts
  = RangeChecking
  | RangeChecked RangeCheck
  | RangeCheckFailed T.Text

data RangeCheck = RangeCheck
  { rcViewer :: T.Text
  , rcPushed :: Map.Map T.Text GitHub.PushedHead
  }

data Picker = Picker
  { pkMode :: PickerMode
  , pkInput :: T.Text
  , pkAll :: [FilePath]
  , pkMatches :: [T.Text]
  , pkTargets :: [(FilePath, Int)]
  , pkSel :: Int
  , pkExpanded :: Set.Set T.Text
  }

-- The selector that was last on screen, kept whole so it can be brought
-- back exactly as it was left — the query typed into it, what that
-- matched, and which row was under the cursor.
--
-- Two overlays answer to this. The tree is the file finder, flat or
-- hierarchical; the picker is buffers, commits, branches, repositories
-- and project search. Which of the two it was is part of what gets
-- remembered, because coming back to the other one is not coming back.
data Selector
  = LastTree TreeView
  | LastPicker Picker

-- The note editor overlay: a small modal buffer over the lines it will
-- annotate (resolved when the popup opened).
data NotePopup = NotePopup
  { npEd :: Modal.EdState
  , npPurpose :: PopupPurpose
  }

-- What saving the popup buffer means: a post in a note conversation on
-- some lines, or the amended message of the commit under review.
-- Your place in a repository you have stepped away from.
--
-- Buffers are deliberately not kept. Coming back reloads from disk,
-- because the reason you left may well have been to let an agent work
-- there, and a stale buffer would be worse than no memory at all. A
-- rebase in progress needs no remembering either — it lives in .git and
-- is read back on arrival. What is worth keeping is where you were
-- looking and what you had asked to see.
data RepoPlace = RepoPlace
  { rpMode :: Git.ReviewMode
  , rpTreeMode :: Git.ReviewMode
  , rpFile :: FilePath
  , rpHunk :: Int
  , rpWalk :: WalkFilter
  , rpImportanceFloor :: ImportanceFloor
  , rpOpened :: Set.Set FilePath
  , rpAnchor :: Maybe Anchor
  }

-- The hunk under review, remembered by content as well as by position:
-- a refresh can re-split a file and move hunk numbers about, and the
-- keys are what find the same lines again afterwards.
data Anchor = Anchor
  { anPath :: FilePath
  , anHunk :: Int
  , anKeys :: [T.Text]
  }

anchorAt :: FileView -> Int -> Anchor
anchorAt fv h =
  let
    clamped = clampH (fvRuns fv) h
  in
    Anchor
      { anPath = fvPath fv
      , anHunk = clamped
      , anKeys = maybe [] DiffModel.runKeys (safeIdx (fvRuns fv) clamped)
      }

-- Where the anchored hunk sits now: the run sharing the most of its
-- keys, falling back to the remembered position when none do.
anchorHunkIn :: Anchor -> FileView -> Int
anchorHunkIn an fv =
  let
    wanted = Set.fromList (anKeys an)
    overlap r = length (filter (`Set.member` wanted) (DiffModel.runKeys r))
    scored = zip (map overlap (fvRuns fv)) [0 ..]
  in
    case filter ((> 0) . fst) scored of
      [] -> clampH (fvRuns fv) (anHunk an)
      hits -> snd (maximum hits)

data TourToStart = TourToStart
  { ttsSubject :: T.Text
  , ttsAskedAt :: Clock.UTCTime
  }
  deriving (Eq, Show)

data TourMark = TourMark
  { tmStop :: Int
  , tmTotal :: Int
  , tmTitle :: Maybe T.Text
  , tmNote :: Maybe T.Text
  }
  deriving (Eq)

data WalkFilter = WalkAll | WalkPending | WalkUnresolved | WalkTour
  deriving (Eq)

walkCycle :: [WalkFilter]
walkCycle = [WalkPending, WalkUnresolved, WalkTour, WalkAll]

walkLabel :: WalkFilter -> T.Text
walkLabel w =
  case w of
    WalkAll -> "all"
    WalkPending -> "pending"
    WalkUnresolved -> "unresolved"
    WalkTour -> "tour"

nextWalkFilter :: WalkFilter -> WalkFilter
nextWalkFilter w =
  case w of
    WalkPending -> WalkUnresolved
    WalkUnresolved -> WalkTour
    WalkTour -> WalkAll
    WalkAll -> WalkPending

data ImportanceFloor = AnyImportance | AtLeast Store.Importance
  deriving (Eq)

importanceFloorCycle :: [ImportanceFloor]
importanceFloorCycle = AnyImportance : map AtLeast (reverse (drop 1 Store.importanceLevels))

importanceFloorLabel :: ImportanceFloor -> T.Text
importanceFloorLabel threshold =
  case threshold of
    AnyImportance -> "any"
    AtLeast level -> Store.importanceText level

nextImportanceFloor :: ImportanceFloor -> ImportanceFloor
nextImportanceFloor threshold =
  case dropWhile (/= threshold) importanceFloorCycle of
    (_ : next : _) -> next
    _ -> AnyImportance

data PopupPurpose
  = NoteOn NotePlan
  | AmendMessage AmendTarget
  | WorkFor WorkPopup

{- | A ! or ? note being written: the lines it is about, and the
conversations already on them it could join instead.
-}
data NotePlan = NotePlan
  { planVerdict :: Store.Verdict
  , planSpan :: Conv.LineSpan
  , planUndo :: MarkUndo
  , planChoices :: [NoteChoice]
  , planChosen :: Int
  , planBase :: [T.Text]
  , planBuffer :: Maybe [T.Text]
  , planRows :: [DiffModel.RowR]
  }

data NoteChoice
  = NewNote
  | ReplyNote Conv.Conversation
  | JoinNote Conv.Conversation
  | ReplyOutdated Conv.Conversation

{- | A popup that writes to the conversation store: a reply, a question
for the agent, a new comment, or your pending text opened again.
-}
data WorkPopup = WorkPopup
  { wpAction :: WorkAction
  , wpConv :: Maybe Conv.ConversationId
  , wpPlace :: T.Text
  , wpOpenedWith :: T.Text
  , wpChoices :: [Conv.Conversation]
  , wpChosen :: Int
  , wpReturnToSubmit :: Bool
  , wpLog :: LogView
  }

data LogView
  = FoldedLog
  | UnfoldedLog
  deriving (Eq)

data WorkAction
  = ReplyTo Conv.Target T.Text
  | AskOn AgentRemark Conv.Target
  | AnswerNote Conv.Target
  | CommentOn Conv.Anchor
  | EditPending Conv.WorkId WorkOrigin
  | EditNote Conv.WorkId
  | TakeProposal Conv.WorkId Conv.Target T.Text
  | EditPosted GitHub.CommentKind Store.CommentId

data AgentRemark
  = FlagRemark
  | AskRemark
  deriving (Eq)

remarkVerdict :: AgentRemark -> Store.Verdict
remarkVerdict r =
  case r of
    FlagRemark -> Store.Flagged
    AskRemark -> Store.Questioned

-- | Which popup a pending text was written in, so `e` reopens the same one.
data WorkOrigin
  = ReplyOrigin T.Text
  | CommentOrigin
  | AskOrigin

data CitePicker = CitePicker
  { cpCommits :: [Git.CitedCommit]
  , cpAt :: Int
  }

{- | The :submit dialog: the review's event and summary, and the list of
everything pending, placed as it will post.
-}
data SubmitDialog = SubmitDialog
  { sdEvent :: Maybe GitHub.ReviewEvent
  , sdEvents :: EventChoice
  , sdSummary :: Modal.EdState
  , sdFocus :: SubmitFocus
  , sdSel :: Int
  , sdDeleting :: Bool
  , sdItems :: [Submit.Placed]
  , sdFailure :: Maybe T.Text
  }

data EventChoice = CommentOnly | AnyEvent
  deriving (Eq)

data SubmitFocus = SummaryFocus | ListFocus
  deriving (Eq)

data Inbox = Inbox
  { ibSel :: Maybe Conv.ConversationId
  , ibFilter :: T.Text
  , ibFocus :: InboxFocus
  , ibScroll :: Int
  }

data InboxFocus = InboxList | InboxFiltering
  deriving (Eq)

data TourOverview = TourOverview
  { toStops :: [TourStop]
  , toSel :: Int
  , toHere :: Maybe Int
  , toScroll :: Int
  , toLeftOut :: T.Text
  }

data TourPlay = TourPlay
  { tpId :: Int
  , tpAhead :: [T.Text]
  , tpPlayed :: Int
  , tpTotal :: Int
  , tpPace :: PlayPace
  }

data PlayPace = PaceBySize | PaceFixed Int

data TourStop = TourStop
  { tsNumber :: Int
  , tsTitle :: Maybe T.Text
  , tsNote :: T.Text
  , tsPlaces :: [(T.Text, Int)]
  }

-- | The PR view is up; pvStop says which post or commit is selected.
data PullView = PullView
  { pvStop :: Maybe Stop
  , pvDeleting :: Bool
  }
  deriving (Eq)

emptyPullView :: PullView
emptyPullView = PullView {pvStop = Nothing, pvDeleting = False}

data Stop
  = PostStop Conv.ConversationId Int
  | CommitStop T.Text
  | DescriptionStop
  deriving (Eq)

-- | The eight reactions offered on one posted comment or the description.
data ReactionPicker = ReactionPicker
  { rkSubject :: GitHub.ReactionSubject
  , rkOwner :: T.Text -- "your comment" or "<login>'s description"
  , rkReactions :: Conv.Reactions
  , rkPreview :: T.Text
  }

{- | Where an outdated conversation draws: the file, and the line git
maps its old lines to, 1-based, with 0 for before the first line.
-}
data Outdated = Outdated
  { outdatedPath :: T.Text
  , outdatedLine :: Int
  }
  deriving (Eq, Show)

-- | The selected post: a conversation and the index of the post in it.
data Band = Band
  { bandConv :: Conv.ConversationId
  , bandPost :: Int
  , bandDeleting :: Bool
  }
  deriving (Eq)

-- | A yes-or-no question before something irreversible; `y` runs it.
data Confirm = Confirm
  { confirmText :: T.Text
  , confirmRun :: Brick.EventM Name St ()
  }

data AmendTarget
  = {- | the paths that will be staged along with the message, so the popup
    can show them before you commit to them (empty at a rebase stop,
    where :continue owns the folding)
    -}
    AmendHead [FilePath]
  | -- | a conflict stop, whose commit :continue has yet to make
    AmendStoppedCommit

-- What a mark changed, kept so that escaping out of the note it opened
-- can put it back exactly.
data MarkUndo = MarkUndo
  { muRows :: [(T.Text, T.Text, T.Text, Int)] -- the rows it wrote
  , muBefore :: Map.Map T.Text (Maybe Store.Verdict) -- what those keys were
  , muCounts :: Map.Map Store.Verdict Int -- the session tallies before it
  , muPunch :: [(FilePath, Int, Store.Verdict)]
  }

data FileView = FileView
  { fvPath :: FilePath
  , fvBase :: [T.Text]
  , fvEd :: Modal.EdState
  , fvRows :: [DiffModel.RowR]
  , -- Which columns of each row the word diff marks, one entry per row.
    -- Worked out for whole blocks rather than for the rows on screen:
    -- pairing needs the removals and the additions it chooses between,
    -- and a block cut off by the edge of the render window offers the
    -- tail of one against the head of the other, which pairs lines that
    -- have nothing to do with each other. Left lazy, so a file nothing
    -- has looked at pays nothing, and rebuilt with the rows it belongs
    -- to, which is what keeps it from going stale.
    fvEmph :: [[(Int, Int)]]
  , fvRowCount :: !Int -- length fvRows; wanted twice a frame, so carried
  , fvOrigin :: !Int -- first display row the body draws; see bodyWindow
  , fvRuns :: [DiffModel.Run]
  , fvToks :: [[Highlight.Seg]]
  , fvOldToks :: Maybe OldToks
  , fvStale :: Bool
  , fvDeleted :: Bool -- the change set removed this file; there is no working copy
  , fvHighlighted :: Bool -- real syntax colors computed yet? plain until shown
  , fvHl :: Maybe TS.Highlighter -- vendored tree-sitter grammar, when we have one
  , fvRunDecls :: [T.Text] -- per run: the top-level declaration it falls under
  , fvRemarks :: [Remark]
  , fvThreads :: Map.Map Int [Conv.ConversationId] -- display row -> the conversations drawn under it
  , fvPending :: !Int
  , fvMtime :: Maybe Clock.UTCTime
  }

-- The new side of the diff, and the buffer every row calculation is
-- measured against. A deleted file has no working copy at all, but its
-- editor buffer still holds the single empty line a text zipper cannot
-- do without. Counting that line would diff it as an added blank and
-- would push every removed row's resting point one line past the end of
-- the buffer, where no cursor can ever reach it — so a deletion that
-- nothing has typed into answers with no lines whatsoever.
bufferNewLines :: FileView -> [T.Text]
bufferNewLines fv =
  if untouchedDeletion fv
    then []
    else Modal.bufferLines (fvEd fv)

untouchedDeletion :: FileView -> Bool
untouchedDeletion fv =
  fvDeleted fv && Modal.bufferLineCount (fvEd fv) == 1 && Modal.bufferLines (fvEd fv) == [""]

data OldToks = OldToks
  { otBase :: [T.Text]
  , otLines :: [[Highlight.Seg]]
  }

data St = St
  { stFiles :: [FileView]
  , stCurF :: Int
  , stCurH :: Int
  , stVerdicts :: Map.Map T.Text Store.Verdict
  , stMsg :: T.Text
  , stRoot :: FilePath
  , stMode :: Git.ReviewMode
  , stTreeMode :: Git.ReviewMode
  , stConn :: SQLite.Connection
  , stPassId :: DataInt.Int64
  , stCounts :: Map.Map Store.Verdict Int
  , stPunch :: [(FilePath, Int, Store.Verdict)]
  , stTray :: Bool
  , stSoftWrap :: Bool
  , stLastGit :: Double
  , stLastRefPoll :: Double
  , stGitQueued :: Bool
  , stChan :: BChan.BChan REvent
  , stWatch :: FilePath -> IO () -- watch one directory, once
  , stPrompt :: Maybe Prompt -- the / search or : command prompt, while open
  , stLastSearch :: T.Text
  , stBorder :: V.Attr -- concrete attr for raw border fills
  , stAttrs :: Brick.AttrMap
  , stHls :: TS.HighlighterTable
  , stWalk :: WalkFilter -- which hunks ]/[ and the tray admit
  , stImportance :: Map.Map T.Text Store.Importance
  , stImportanceFloor :: ImportanceFloor
  , stFileScope :: Git.FileScope -- does the file dialog list ignored files too
  , stRebase :: Maybe Git.RebaseStatus -- a paused rebase the session is following
  , stWritten :: Set.Set FilePath -- files written since the last commit-shaped action
  , stLastMarked :: [T.Text] -- keys of the most recent verdict, for :note
  , stLastRows :: [(T.Text, T.Text, T.Text, Int)] -- and the rows it wrote, to undo it
  , stOpened :: Set.Set FilePath -- files opened by hand, pinned across refreshes
  , stPicker :: Maybe Picker
  , stLastSelector :: Maybe Selector -- brought back by ␣', as it was
  , -- where the tray viewport was sitting as of the last event: the
    -- first row on screen and how many fit. Only the band around it is
    -- actually drawn; see tray.
    stTraySeen :: (Int, Int)
  , stTitleHost :: TitleHost
  , stTitle :: T.Text
  , stNotePopup :: Maybe NotePopup
  , stThreads :: Map.Map T.Text [Store.Post] -- note conversations by line key, posts in order
  , stWork :: Conv.OwnWork
  , stConversations :: [Conv.Conversation]
  , stOutdated :: Map.Map Conv.ConversationId Outdated -- where a conversation whose lines left the file draws now
  , stBand :: Maybe Band -- the post the keys act on, when the cursor has entered a thread in the diff
  , stFoldFlipped :: Set.Set Store.RemoteThreadId -- threads za opened or folded against their default
  , stOpenDetails :: Set.Set (Conv.ConversationId, Int) -- posts whose details blocks za opened
  , stOpenCommits :: Set.Set T.Text
  , stConfirm :: Maybe Confirm
  , stCiting :: Maybe CitePicker -- the commit picker a popup opened with C-g
  , stZPending :: Bool -- a z waiting for its a, to fold
  , stReacting :: Maybe ReactionPicker
  , stSubmit :: Maybe SubmitDialog
  , stSending :: Maybe SubmitDialog
  , stInbox :: Maybe Inbox
  , stTourOverview :: Maybe TourOverview
  , stTourPlay :: Maybe TourPlay
  , stFollow :: FollowMode
  , stAgentHeld :: Maybe AgentHeld
  , stClaudeLine :: Maybe ClaudeLine
  , stSpotlight :: Maybe Spotlight
  , stPullView :: Maybe PullView -- the pull request's own page, over the body
  , stNow :: Clock.UTCTime -- wall clock, for ages; moved on the attending beat
  , stTour :: [Store.TourStep]
  , stTourKeys :: Map.Map T.Text Int
  , stTourMarks :: Map.Map T.Text TourMark
  , stTourLast :: Maybe (Int, Int)
  , stTourToStart :: Maybe TourToStart
  , -- which named group each noted key belongs to. Two notes worded the
    -- same are two notes, and only the name says so.
    stNoteGroups :: Map.Map T.Text T.Text
  , stSpace :: Bool -- the space menu prefix is pending
  , stConfig :: Config.Config
  , stCmdFiles :: [T.Text] -- completion caches, filled when : opens
  , stCmdDirs :: [T.Text]
  , stCmdRefs :: [T.Text]
  , stPromptCycle :: Maybe (T.Text, Int) -- Tab cycling: typed base + applied index
  , stEmacsPrefix :: Maybe Char -- a pending C-c / C-x chord (emacs keymap)
  , stIdleGo :: Bool -- a pending g with no file open to hold it
  , stComposing :: Maybe T.Text -- repository we told the store is mid-note
  , stAttending :: ([T.Text], [T.Text]) -- repositories agents wait on / work on
  , stThrob :: !Int -- which frame the watching indicator is on
  , stSettling :: Map.Map T.Text Int -- accepted keys still glowing, frames left
  , stSettleFile :: Maybe FilePath -- the file those keys belong to
  , stBusy :: [T.Text]
  , stRepoInfo :: Map.Map FilePath [T.Text]
  , stCountedVerdicts :: Map.Map T.Text Store.Verdict
  , stCountedThreads :: Map.Map T.Text [Store.Post]
  , stHighlighting :: Maybe FilePath
  , stFindingUses :: Maybe T.Text
  , stJobs :: IORef.IORef Int
  , stSettleBeat :: IORef.IORef Int -- frames the settle timer still owes
  , stWorkSlots :: Concurrent.QSem
  , stEpoch :: !Int
  , stReloading :: Map.Map FilePath Bool
  , stRefreshing :: Bool
  , stLoadedOnce :: Bool
  , stGeneratedOut :: Int
  , stListenerNotice :: Maybe T.Text
  , stVi :: Vi.ViKeys -- a half-typed vi command: count, operator, what it awaits
  , stSearchDir :: Int -- which way / (or vi's ?) last searched: 1 or -1
  , stHeldMove :: HeldMove -- hold the post-mark move until the note popup closes
  , stAltFile :: Maybe (FilePath, Int) -- where Space a bounces back to
  , stAnchor :: Maybe Anchor -- the hunk under review; ' returns here
  , stGrepNav :: Maybe (T.Text, [(FilePath, Int)], Int) -- grep hits n/N walk
  , stInfoPopup :: Maybe (T.Text, T.Text) -- read-only text popup: title, body
  , stKill :: T.Text -- session-wide kill/yank slot, shared across files
  , stClip :: Clipboard.Clipboard -- how this machine reaches the system clipboard
  , stClipSent :: T.Text -- the text remax and the clipboard last agreed on
  , stWatchMode :: WatchMode -- the native watcher was refused; polling instead
  , stBranch :: Maybe T.Text -- Nothing when HEAD is detached
  , stHead :: Maybe (T.Text, T.Text) -- (short sha, subject) of HEAD
  , stTree :: Maybe TreeView -- the project tree overlay, while it is open
  , stHelp :: Bool -- the keybinding cheat sheet is up
  , stRoots :: [FilePath] -- repositories this session can switch between
  , stWorktrees :: [FilePath] -- pull request worktrees entered this session, kept in stRoots across rescans
  , stStory :: Maybe FilePath -- the folder they sit in, when this is a story
  , stPlaces :: Map.Map FilePath RepoPlace -- where you were in each
  , stPullMeta :: Maybe GitHub.PullMeta
  , stPullPoll :: PullPoll
  , stBaseAt :: Maybe T.Text -- short sha of a pull request's diff base
  , stPullLocal :: Maybe Git.PullLocal
  }

data PollFlight = PollIdle | PollRunning
  deriving (Eq, Show)

data PullPoll = PullPoll
  { ppCache :: Maybe PullPoll.PollCache
  , ppSnapshot :: Maybe PullPoll.Snapshot
  , ppFlight :: PollFlight
  , ppStarted :: Double
  , ppLastOk :: Maybe Double
  , ppFailure :: Maybe T.Text
  , ppNow :: Double
  , ppExcerptToks :: Map.Map Store.RemoteThreadId [[Highlight.Seg]]
  }

noPullPoll :: PullPoll
noPullPoll =
  PullPoll
    { ppCache = Nothing
    , ppSnapshot = Nothing
    , ppFlight = PollIdle
    , ppStarted = 0
    , ppLastOk = Nothing
    , ppFailure = Nothing
    , ppNow = 0
    , ppExcerptToks = Map.empty
    }

data CommitWalk = CommitWalk
  { cwPull :: Git.PullRequest
  , cwCommits :: [PullPoll.PullCommit]
  , cwIndex :: Int
  }

pullCommitWalk :: St -> Maybe CommitWalk
pullCommitWalk st =
  case (stMode st, ppSnapshot (stPullPoll st)) of
    (Git.AtPull pr Git.ReadOnly, Just snap)
      | PullPoll.snapshotPull snap == Git.prNumber pr && Git.prBase pr == Git.prTip pr <> "^" -> do
          let
            commits = PullPoll.snapshotCommits snap
          i <- List.findIndex ((== Git.prTip pr) . PullPoll.pullCommitSha) commits
          Just CommitWalk {cwPull = pr, cwCommits = commits, cwIndex = i}
    _ -> Nothing

openPullState :: St -> Maybe GitHub.PullState
openPullState st =
  case (Git.subjectOf (stMode st), stPullMeta st) of
    (Git.Pull pr _, Just meta) | GitHub.metaNumber meta == Git.prNumber pr -> Just (GitHub.metaState meta)
    _ -> Nothing

noteRetention :: St -> NoteArchive.Retention
noteRetention = Config.cfgNoteRetention . stConfig

repoText :: St -> T.Text
repoText = T.pack . stRoot

subjectCrumb :: St -> T.Text
subjectCrumb st =
  case Git.subjectOf (stMode st) of
    Git.Pull pr _ -> "PR #" <> tshow (Git.prNumber pr)
    _ -> Git.modeLabel (stMode st)

titleCrumb :: St -> T.Text
titleCrumb st =
  subjectCrumb st <> " \8250 " <> maybe "all clear" (T.pack . fvPath) (currentFileMay st)

currentFile :: St -> FileView
currentFile st = stFiles st !! stCurF st

currentFileMay :: St -> Maybe FileView
currentFileMay st = safeIdx (stFiles st) (stCurF st)

currentBand :: St -> Maybe Band
currentBand st =
  case stPullView st of
    Just pv -> case pvStop pv of
      Just (PostStop cid i) -> Just (Band cid i (pvDeleting pv))
      _ -> Nothing
    Nothing -> stBand st

setBand :: Maybe Band -> St -> St
setBand band s =
  case (stPullView s, band) of
    (Just _, Just b) -> s {stPullView = Just PullView {pvStop = Just (PostStop (bandConv b) (bandPost b)), pvDeleting = bandDeleting b}}
    (Just PullView {pvStop = Just (PostStop _ _)}, Nothing) -> setStop Nothing s
    (Just _, Nothing) -> s
    (Nothing, _) -> s {stBand = band}

setStop :: Maybe Stop -> St -> St
setStop stop s = s {stPullView = emptyPullView {pvStop = stop} <$ stPullView s}

overBand :: (Band -> Band) -> St -> St
overBand f s = maybe s (\b -> setBand (Just (f b)) s) (currentBand s)

-- The base the session actually diffs against right now: mid-rebase the
-- stopped commit is under review (its parent is the base) — except a
-- conflict stop, where the commit isn't made yet and the resolution work
-- in the tree is the story.
rebaseEffMode :: Maybe Git.RebaseStatus -> Git.ReviewMode -> Git.ReviewMode
rebaseEffMode mRebase mode =
  let
    stopped rs = if Git.rebaseConflicted rs then Git.VsRef "HEAD" else Git.VsRef "HEAD^"
  in
    case (Git.subjectOf mode, mRebase) of
      (Git.WorkingTree, Just rs) -> stopped rs
      (Git.Pull _ Git.Checkout, Just rs) -> stopped rs
      _ -> mode

data FlagRule
  = FlagsAllowed
  | FlagsRefused
  deriving (Eq)

flagRule :: St -> FlagRule
flagRule st =
  case Git.subjectOf (effectiveMode st) of
    Git.Pull _ Git.ReadOnly -> FlagsRefused
    _ -> FlagsAllowed

effectiveMode :: St -> Git.ReviewMode
effectiveMode st = rebaseEffMode (stRebase st) (stMode st)

effectiveScreenLines :: St -> Bool
effectiveScreenLines st = stSoftWrap st && Config.cfgScreenLines (stConfig st)

rebaseShown :: St -> Maybe Git.RebaseStatus
rebaseShown st =
  case Git.subjectOf (stMode st) of
    Git.WorkingTree -> stRebase st
    _ -> Nothing

whenWritable :: (Git.Writable -> Brick.EventM Name St ()) -> Brick.EventM Name St ()
whenWritable act = do
  st <- State.get
  case Git.writable (effectiveMode st) of
    Right grant -> act grant
    Left tip -> setMsg (readOnlyMsg tip)

settleLevel :: St -> Maybe Int
settleLevel st =
  if Map.null (stSettling st) then Nothing else Just (maximum (Map.elems (stSettling st)))

readOnlyMsg :: T.Text -> T.Text
readOnlyMsg tip =
  "reviewing " <> tip <> " read-only \8212 :mode tree returns to the working tree"

-- The file watcher ---------------------------------------------------------

fileDir :: FilePath -> FilePath -> FilePath
fileDir root path = FilePath.normalise (root </> FilePath.takeDirectory path)

clampH :: [DiffModel.Run] -> Int -> Int
clampH rs h = max 0 (min h (length rs - 1))

-- The element at an index, if the list reaches that far.
--
-- Counted to rather than measured first: asking `i < length xs` walks
-- the whole list before the index does, so reading one hunk out of a
-- file that has thousands cost a walk over all of them twice. That is
-- charged per lookup, and the frame asks per hunk.
safeIdx :: [a] -> Int -> Maybe a
safeIdx xs i =
  if i < 0
    then Nothing
    else case drop i xs of
      (x : _) -> Just x
      [] -> Nothing

tshow :: Show a => a -> T.Text
tshow = T.pack . show

generatedNotice :: St -> Maybe T.Text
generatedNotice st =
  case stGeneratedOut st of
    0 -> Nothing
    1 -> Just "1 generated file left out"
    n -> Just (tshow n <> " generated files left out")

-- The app ----------------------------------------------------------------------

showHelp :: Brick.EventM Name St ()
showHelp = State.modify (\s -> s {stHelp = True})

-- The persistent session's resting state: nothing to review, but the
-- watcher is live and new work will wake the screen on its own.
-- The resting screen names the way out that fits the session it is in:
-- with other checkouts in reach, a clean one is most often a cue to go
-- and look at the next, and gr is hard to guess from an empty pane.
-- How to leave, and how to reach the command line, in the words of the
-- keymap the reader chose.
--
-- The command is q whatever they are using, but the way to it is not.
-- Emacs has no : — it opens the command line with M-x, so telling an
-- emacs reader to press : is telling them to type a colon into their
-- buffer — and it has its own chord for leaving outright, which is the
-- one that hand will reach for.
quitKeys :: Config.KeyMode -> T.Text
quitKeys mode = case mode of
  Config.KeysEmacs -> "C-x C-c"
  _ -> ":q"

promptKeys :: Config.KeyMode -> T.Text
promptKeys mode = case mode of
  Config.KeysEmacs -> "M-x"
  _ -> ":"

-- What the tray shows: one line per file (with a count of its hidden
-- hunks), one line per hunk still worth a row. Reviewed hunks collapse
-- under their file (in pending-only mode, all settled hunks do); the
-- current hunk is always shown regardless.
data TrayEntry
  = TrayFile Int Int -- file index, hidden hunk count
  | TrayHunk Int Int -- file index, hunk index
  | TrayRemark Int Int -- file index, index into that file's remarks

-- Remarks on lines nobody has changed: the buffer row to sit on, the key
-- they are recorded under, and the line itself.
--
-- Derived rather than carried on the FileView, because whether a line
-- bears one depends on the verdicts, which the rebuild that builds the
-- rows knows nothing about.
data Remark = Remark
  { rmRow :: !Int
  , rmKey :: !T.Text
  , rmText :: !T.Text
  }

data NoteLine = NoteLine
  { nlAuthor :: T.Text
  , nlOpens :: Bool
  , nlText :: T.Text
  }
  deriving (Eq)

data GuideLine
  = GuideTour NoteLine
  | GuideImportance Store.Importance
  deriving (Eq)

searchSigil :: St -> T.Text
searchSigil st = if stSearchDir st < 0 then "?" else "/"

data HeldMove = NotHeld | Holding | Held PostMark

data PostMark = ToNextPending | SelectLine Int | CursorTo Int

data Chord
  = CancelKey
  | PrefixStarted
  | PrefixedKey V.Event
  | PlainKey V.Event

readChord :: V.Event -> Brick.EventM Name St Chord
readChord ev = do
  st <- State.get
  State.modify (\s -> s {stEmacsPrefix = Nothing})
  let
    emacs = Config.cfgKeys (stConfig st) == Config.KeysEmacs
    ctrlC = ev == V.EvKey (V.KChar 'c') [V.MCtrl]
  case stEmacsPrefix st of
    Just 'c'
      | emacs ->
          pure (if ev == V.EvKey (V.KChar 'k') [V.MCtrl] then CancelKey else PrefixedKey ev)
    _
      | ctrlC && emacs -> do
          State.modify (\s -> s {stEmacsPrefix = Just 'c'})
          pure PrefixStarted
      | ctrlC -> pure CancelKey
      | otherwise -> pure (PlainKey ev)

cancelKeyText :: Config.KeyMode -> T.Text
cancelKeyText keys =
  case keys of
    Config.KeysEmacs -> "C-c C-k"
    _ -> "C-c"

showPullView :: St -> St
showPullView s = s {stPullView = Just emptyPullView, stBand = Nothing, stVi = Vi.viIdle}

hidePullView :: St -> St
hidePullView s = s {stPullView = Nothing, stBand = Nothing}

setMsg :: T.Text -> Brick.EventM Name St ()
setMsg t = State.modify (\s -> s {stMsg = t})

-- Browsing and shape in one overlay: the repository's files, decorated
-- per file the way git diff --stat is, and expandable a level further so
-- a file opens into its hunks. That last level makes this the tray's
-- file-to-hunk list with directories on top, which is why the model
-- lives in Remax.Tree and knows nothing about being drawn in a float.
-- The same dialog, seen two ways. Flat is the file finder: every file on
-- one level, ranked best-match-first. Hierarchy is the project tree:
-- structure kept, order meaningful. They were two commands answering one
-- question, so Tab now moves between them without dropping the filter —
-- a flat row is just a tree row whose label happens to be the whole path.
data TreeMode = TreeHierarchy | TreeFlat
  deriving (Eq)

data TreeView = TreeView
  { tvMode :: TreeMode
  , tvRoot :: Tree.TreeNode
  , tvAll :: [(FilePath, Maybe Git.PathStat)] -- every file, for flat mode
  , tvExpanded :: Set.Set FilePath -- directories and files alike
  , tvSel :: Int
  , tvInput :: T.Text
  , tvOp :: Maybe TreeOp -- the file menu, mid-operation
  }

-- Making, moving and unmaking files, from the list that already shows
-- them. Reviewing turns up work — a file wants splitting, a scratch file
-- has served its purpose — and dropping to a shell to do it loses the
-- session's place.
--
-- OpMenu is the leader's list. OpNaming carries the action and the path
-- typed so far. OpConfirming is the one irreversible action asking
-- first: everything else can be undone by doing the opposite, and a
-- delete cannot.
data TreeOp
  = OpMenu
  | OpNaming FileAction T.Text
  | OpConfirming FilePath

-- Each carries the path it works from: the directory a new thing lands
-- in, or the path being renamed, copied or removed.
data FileAction
  = NewFile FilePath
  | NewDir FilePath
  | RenamePath FilePath
  | DuplicatePath FilePath

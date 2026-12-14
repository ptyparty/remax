{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

module Remax.UI.Action.Settings
  ( settingNames
  , showSettings
  , showSetting
  , applySet
  , toggleIgnoreWs
  , toggleGenerated
  , toggleSoftWrap
  , toggleFollow
  , setMode
  , returnToTree
  , setBaseRef
  , setRef
  , setBaseBranch
  ) where

import Brick qualified as Brick
import Control.Monad qualified as Monad
import Control.Monad.IO.Class qualified as MonadIO
import Control.Monad.State qualified as State
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Read qualified as TR
import Remax.Config qualified as Config
import Remax.DiffModel qualified as DiffModel
import Remax.Git qualified as Git
import Remax.NoteArchive qualified as NoteArchive
import Remax.Store qualified as Store
import Remax.Theme qualified as Theme
import Remax.UI.Core.Attrs qualified as Attrs
import Remax.UI.Core.Tour qualified as Tour
import Remax.UI.Core.Types qualified as Types
import Remax.UI.Model.Load qualified as Load
import Remax.UI.Model.Nav qualified as Nav
import Remax.Vi qualified as Vi

-- Settings management: :set with no arguments lists everything, one
-- argument shows a value, two applies it — live and persisted to the
-- config file.
settingNames :: [T.Text]
settingNames =
  [ "keys"
  , "scrolloff"
  , "note-on-flag"
  , "archive-notes"
  , "ignore-whitespace"
  , "ignore-generated"
  , "word-diff"
  , "untracked"
  , "settle"
  , "tray"
  , "soft-wrap"
  , "screen-lines"
  , "split-threshold"
  , "piece-min"
  , "piece-max"
  , "pr-worktree"
  , "theme"
  ]

settingValue :: Config.Config -> T.Text -> T.Text
settingValue cfg key =
  case key of
    "keys" -> Config.keyModeToText (Config.cfgKeys cfg)
    "scrolloff" -> Types.tshow (Config.cfgScrolloff cfg)
    "note-on-flag" -> if Config.cfgNoteOnFlag cfg then "1" else "0"
    "archive-notes" -> case Config.cfgNoteRetention cfg of
      NoteArchive.ArchiveNotes -> "1"
      NoteArchive.DeleteNotes -> "0"
    "ignore-whitespace" -> DiffModel.whitespaceModeToText (Config.cfgWhitespace cfg)
    "ignore-generated" -> case Config.cfgGenerated cfg of
      Config.GeneratedLeftOut -> "1"
      Config.GeneratedReviewed -> "0"
    "word-diff" -> if Config.cfgWordDiff cfg then "1" else "0"
    "untracked" -> if Config.cfgUntracked cfg then "1" else "0"
    "settle" -> if Config.cfgSettle cfg then "1" else "0"
    "tray" -> if Config.cfgTray cfg == Config.TrayOpen then "1" else "0"
    "soft-wrap" -> if Config.cfgSoftWrap cfg then "1" else "0"
    "screen-lines" -> if Config.cfgScreenLines cfg then "1" else "0"
    "split-threshold" -> Types.tshow (DiffModel.splitThreshold (Config.cfgSplit cfg))
    "piece-min" -> Types.tshow (DiffModel.pieceMin (Config.cfgSplit cfg))
    "piece-max" -> Types.tshow (DiffModel.pieceMax (Config.cfgSplit cfg))
    "pr-worktree" -> Config.cfgPrWorktree cfg
    "theme" -> Config.themeChoiceToText (Config.cfgTheme cfg)
    _ -> "?"

showSettings :: Brick.EventM Types.Name Types.St ()
showSettings = do
  st <- State.get
  let
    one k = k <> "=" <> settingValue (Types.stConfig st) k
  Types.setMsg (T.intercalate "  " (map one settingNames))

showSetting :: T.Text -> Brick.EventM Types.Name Types.St ()
showSetting key = do
  st <- State.get
  if key `elem` settingNames
    then Types.setMsg (key <> " = " <> settingValue (Types.stConfig st) key)
    else Types.setMsg ("unknown setting: " <> key)

applySet :: T.Text -> T.Text -> Brick.EventM Types.Name Types.St ()
applySet key val = do
  st <- State.get
  let
    cfg = Types.stConfig st
    asInt = case TR.signed TR.decimal val of
      Right (n, rest) | T.null rest -> Just (n :: Int)
      _ -> Nothing
    finish :: Config.Config -> Brick.EventM Types.Name Types.St () -> Brick.EventM Types.Name Types.St ()
    finish newCfg after = do
      State.modify (\s -> s {Types.stConfig = newCfg})
      MonadIO.liftIO (Config.persistSetting key val)
      after
      Types.setMsg (":set " <> key <> " = " <> val)
    withInt build after = case asInt of
      Just n -> finish (build n) after
      Nothing -> Types.setMsg (key <> " wants a number")
    splitWith f = f (Config.cfgSplit cfg)
  case key of
    "keys"
      | val `elem` Config.keyModeNames || val == "vim" ->
          -- switching family mid-command would strand a half-typed one
          finish cfg {Config.cfgKeys = Config.keyModeFromText val} (State.modify (\s -> s {Types.stVi = Vi.viIdle}))
      | otherwise -> Types.setMsg ("keys = " <> T.intercalate " | " Config.keyModeNames)
    "scrolloff" -> withInt (\n -> cfg {Config.cfgScrolloff = max 0 n}) (pure ())
    "note-on-flag" ->
      withInt (\n -> cfg {Config.cfgNoteOnFlag = n /= 0}) (pure ())
    "archive-notes" ->
      withInt
        (\n -> cfg {Config.cfgNoteRetention = if n /= 0 then NoteArchive.ArchiveNotes else NoteArchive.DeleteNotes})
        (pure ())
    -- both change what the diff says, so every file is decorated again
    "ignore-whitespace" ->
      case DiffModel.whitespaceModeFromText val of
        Just mode -> finish cfg {Config.cfgWhitespace = mode} Load.rebuildAllFiles
        Nothing -> Types.setMsg "ignore-whitespace = 0 | 1 | indent"
    "word-diff" ->
      withInt (\n -> cfg {Config.cfgWordDiff = n /= 0}) (pure ())
    "settle" ->
      withInt (\n -> cfg {Config.cfgSettle = n /= 0}) (pure ())
    "tray" ->
      withInt
        (\n -> cfg {Config.cfgTray = if n /= 0 then Config.TrayOpen else Config.TrayClosed})
        (State.modify (\s -> s {Types.stTray = Config.cfgTray (Types.stConfig s) == Config.TrayOpen}))
    "soft-wrap" ->
      withInt
        (\n -> cfg {Config.cfgSoftWrap = n /= 0})
        (Nav.withCursorHeld (State.modify (\s -> s {Types.stSoftWrap = Config.cfgSoftWrap (Types.stConfig s)})))
    "screen-lines" ->
      withInt (\n -> cfg {Config.cfgScreenLines = n /= 0}) (pure ())
    -- this one changes which files are in the review at all, so the
    -- change set is asked for again rather than merely redecorated
    "untracked" ->
      withInt (\n -> cfg {Config.cfgUntracked = n /= 0}) Load.refreshGit
    "ignore-generated" ->
      withInt
        (\n -> cfg {Config.cfgGenerated = if n /= 0 then Config.GeneratedLeftOut else Config.GeneratedReviewed})
        Load.forceGitRefresh
    "split-threshold" ->
      withInt
        (\n -> cfg {Config.cfgSplit = splitWith (\sc -> sc {DiffModel.splitThreshold = max 1 n})})
        Load.rebuildAllFiles
    "piece-min" ->
      withInt
        (\n -> cfg {Config.cfgSplit = splitWith (\sc -> sc {DiffModel.pieceMin = max 1 n})})
        Load.rebuildAllFiles
    "piece-max" ->
      withInt
        (\n -> cfg {Config.cfgSplit = splitWith (\sc -> sc {DiffModel.pieceMax = max 2 n})})
        Load.rebuildAllFiles
    "pr-worktree" -> finish cfg {Config.cfgPrWorktree = val} (pure ())
    "theme" ->
      let
        choice = Config.themeChoiceFromText val
      in
        finish cfg {Config.cfgTheme = choice} (applyTheme choice)
    _ -> Types.setMsg ("unknown setting: " <> key)

applyTheme :: Config.ThemeChoice -> Brick.EventM Types.Name Types.St ()
applyTheme choice = do
  theme <- MonadIO.liftIO (Theme.loadTheme choice)
  State.modify (\s -> s {Types.stAttrs = Attrs.mkAttrMap theme, Types.stBorder = Attrs.borderFill theme})

toggleIgnoreWs :: Brick.EventM Types.Name Types.St ()
toggleIgnoreWs = do
  st <- State.get
  applySet "ignore-whitespace" $ case Config.cfgWhitespace (Types.stConfig st) of
    DiffModel.WhitespaceMatters -> "1"
    DiffModel.WhitespaceIgnored -> "indent"
    DiffModel.IndentationIgnored -> "0"

toggleGenerated :: Brick.EventM Types.Name Types.St ()
toggleGenerated = do
  st <- State.get
  applySet "ignore-generated" $ case Config.cfgGenerated (Types.stConfig st) of
    Config.GeneratedLeftOut -> "0"
    Config.GeneratedReviewed -> "1"

toggleSoftWrap :: Brick.EventM Types.Name Types.St ()
toggleSoftWrap = do
  Nav.withCursorHeld (State.modify (\s -> s {Types.stSoftWrap = not (Types.stSoftWrap s)}))
  on <- State.gets Types.stSoftWrap
  Types.setMsg (if on then "soft wrap on" else "soft wrap off")

toggleFollow :: Brick.EventM Types.Name Types.St ()
toggleFollow = do
  st <- State.get
  case Types.stFollow st of
    Types.FollowEdits -> do
      State.modify (\s -> s {Types.stFollow = Types.FollowOff})
      Types.setMsg "stopped following edits"
    Types.FollowOff -> do
      State.modify (\s -> s {Types.stFollow = Types.FollowEdits})
      Types.setMsg "following edits \8212 each change to a file takes you to it"

-- Switch what the session reviews against. Each switch closes the pass
-- and opens a new one, so pass history records what was reviewed vs what.
setMode :: Git.ReviewMode -> Brick.EventM Types.Name Types.St ()
setMode mode = do
  st <- State.get
  ok <- case mode of
    Git.VsRef ref -> MonadIO.liftIO (Git.refExists (Types.stRoot st) ref)
    _ -> pure True
  case (ok, mode) of
    (False, Git.VsRef ref) -> Types.setMsg ("no such ref: " <> ref)
    _ -> installMode st mode

installMode :: Types.St -> Git.ReviewMode -> Brick.EventM Types.Name Types.St ()
installMode st mode = do
  let
    source = Git.sourceOf mode
    changedSubject = source /= Git.sourceOf (Types.stMode st) || Git.subjectText mode /= Git.subjectText (Types.stMode st)
    treeMode = case Git.subjectOf mode of
      Git.WorkingTree -> mode
      _ -> Types.stTreeMode st
  MonadIO.liftIO (Store.finishPass (Types.stConn st) (Types.stPassId st))
  newPass <- MonadIO.liftIO (Store.beginPass (Types.stConn st) (Types.repoText st) (Git.modeLabel mode))
  MonadIO.liftIO (Tour.recordView (Types.stConn st) (Types.stRoot st) (Types.rebaseEffMode (Types.stRebase st) mode))
  tour <- MonadIO.liftIO (Tour.loadTourFor (Types.stConn st) (Types.stRoot st) (Types.rebaseEffMode (Types.stRebase st) mode))
  State.modify $ \s ->
    Types.hidePullView . Tour.installTour tour $
      s
        { Types.stMode = mode
        , Types.stTreeMode = treeMode
        , Types.stPassId = newPass
        , Types.stFiles = if changedSubject then [] else Types.stFiles s
        , Types.stOpened = if changedSubject then Set.empty else Types.stOpened s
        , Types.stWalk = if Types.stWalk s == Types.WalkTour && null tour then Types.WalkPending else Types.stWalk s
        , Types.stTourToStart = if fmap Types.ttsSubject (Types.stTourToStart s) == Just (Git.subjectText mode) then Types.stTourToStart s else Nothing
        }
  Load.forceGitRefresh
  refreshed <- State.get
  Monad.unless
    (null (Types.stFiles refreshed))
    (Types.setMsg ("base: " <> Git.modeLabel mode))

returnToTree :: Brick.EventM Types.Name Types.St ()
returnToTree = do
  st <- State.get
  setMode (Types.stTreeMode st)

setBaseRef :: T.Text -> Brick.EventM Types.Name Types.St ()
setBaseRef base = do
  st <- State.get
  ok <- MonadIO.liftIO (Git.refExists (Types.stRoot st) base)
  case Types.stMode st of
    _ | not ok -> Types.setMsg ("no such ref: " <> base)
    Git.AtPull pr Git.Checkout -> Types.setMsg (Git.pullLabel pr <> " edit mode diffs against the live merge-base \8212 :pr review, then :base picks a range")
    mode@(Git.AtRef rr) -> do
      got <- MonadIO.liftIO (Git.refBaseFor (Types.stRoot st) (Git.rrTip rr) (Just base))
      case got of
        Left e -> Types.setMsg e
        Right resolved -> setMode (Git.withBase (Git.refBaseCommit resolved) mode)
    mode -> setMode (Git.withBase base mode)

subjectTip :: Types.St -> T.Text
subjectTip st =
  case Git.sourceOf (Types.stMode st) of
    Git.FromRef tip -> tip
    Git.FromWorkingTree -> "HEAD"

-- The whole-branch view: base = where this branch forked from the
-- mainline. Purely a diff base — no rebase involved.
setBaseBranch :: Brick.EventM Types.Name Types.St ()
setBaseBranch = do
  st <- State.get
  got <- MonadIO.liftIO (Git.branchRootOf (Types.stRoot st) (subjectTip st))
  case got of
    Left e -> Types.setMsg e
    Right sha -> setBaseRef (T.take 10 sha)

setRef :: T.Text -> Brick.EventM Types.Name Types.St ()
setRef tip = do
  st <- State.get
  ok <- MonadIO.liftIO (Git.refExists (Types.stRoot st) tip)
  if not ok
    then Types.setMsg ("no such ref: " <> tip)
    else do
      got <- MonadIO.liftIO (Git.branchRootOf (Types.stRoot st) tip)
      case got of
        Left e -> Types.setMsg e
        Right sha -> setMode (Git.AtRef (Git.RefReview {Git.rrTip = tip, Git.rrBase = T.take 10 sha}))

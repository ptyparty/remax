{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

module Remax.UI.Draw.Header
  ( gitBar
  , pullBar
  , rebaseBar
  , tourBar
  , claudeBar
  , headerBar
  ) where

import Brick ((<+>))
import Brick qualified as Brick
import Data.List qualified as List
import Data.Maybe qualified as Maybe
import Data.Text qualified as T
import Remax.Git qualified as Git
import Remax.GitHub qualified as GitHub
import Remax.PullPoll qualified as PullPoll
import Remax.Store qualified as Store
import Remax.Submit qualified as Submit
import Remax.UI.Action.Pull qualified as PullAction
import Remax.UI.Core.Attrs qualified as Attrs
import Remax.UI.Core.Threads qualified as Threads
import Remax.UI.Core.Tour qualified as Tour
import Remax.UI.Core.Types qualified as Types
import Remax.UI.Core.Verdict qualified as Verdict
import Remax.UI.Core.Widgets qualified as Widgets
import Remax.UI.Model.Work qualified as WorkModel
import System.FilePath qualified as FilePath

-- Outside a rebase the same full-width slot answers "where am I in git":
-- the branch, and the commit HEAD is on. Same shape as the rebase bar,
-- because it is the same question.
gitBar :: Types.St -> Brick.Widget Types.Name
gitBar st =
  let
    -- with more than one repository in reach, which one you are in is
    -- the first thing the bar has to answer
    repoSeg =
      if length (Types.stRoots st) > 1
        then
          [ Brick.withAttr Attrs.headerFileAttr (Brick.txt (" " <> T.pack (FilePath.takeFileName (Types.stRoot st))))
          , Brick.withAttr Attrs.headerAttr (Brick.txt " ·")
          ]
        else []
    placeWord = case Git.sourceOf (Types.stMode st) of
      Git.FromWorkingTree -> " on "
      Git.FromRef _ -> " at "
    place = case Types.stBranch st of
      Just b ->
        Brick.hBox
          ( repoSeg
              ++ [ Brick.withAttr Attrs.headerAttr (Brick.txt placeWord)
                 , Brick.withAttr Attrs.headerFileAttr (Brick.txt b)
                 ]
          )
      Nothing -> Brick.hBox (repoSeg ++ [Brick.withAttr Attrs.conflictAttr (Brick.txt " detached")])
    commitSeg = case Types.stHead st of
      Nothing -> [Brick.withAttr Attrs.hintAttr (Brick.txt "   no commits yet")]
      Just (sha, subject) ->
        [ Brick.txt " \183 "
        , Brick.withAttr Attrs.rebaseShaAttr (Brick.txt sha)
        , Brick.txt "  "
        , Brick.txt subject
        ]
  in
    Brick.withDefAttr Attrs.headerRebaseAttr . Brick.padRight Brick.Max $
      Brick.hBox (place : commitSeg)

pullBar :: Types.St -> Git.PullRequest -> Git.Editing -> Brick.Widget Types.Name
pullBar st pr editing =
  let
    dot = Brick.withAttr Attrs.headerAttr (Brick.txt " \183 ")
    meta = case Types.stPullMeta st of
      Just m | GitHub.metaNumber m == Git.prNumber pr -> Just m
      _ -> Nothing
    chip = case editing of
      Git.ReadOnly -> " review "
      Git.Checkout -> " edit "
    checksSeg = case fmap GitHub.metaChecks meta of
      Just GitHub.ChecksPass -> Brick.withAttr Attrs.headerOkAttr (Brick.txt "\10003 checks")
      Just GitHub.ChecksFail -> Brick.withAttr Attrs.conflictAttr (Brick.txt "\10007 checks")
      Just GitHub.ChecksRunning -> Brick.txt "\9675 checks"
      Just GitHub.ChecksNone -> Brick.withAttr Attrs.hintAttr (Brick.txt "no checks")
      Nothing -> Brick.withAttr Attrs.hintAttr (Brick.txt "checks \8230")
    endedSeg = case Types.openPullState st >>= GitHub.endedLabel of
      Just label -> dot <+> Brick.withAttr Attrs.conflictAttr (Brick.txt label)
      Nothing -> Brick.emptyWidget
    walkSeg = case Types.pullCommitWalk st of
      Just walk ->
        dot
          <+> Brick.withAttr
            Attrs.headerAttr
            (Brick.txt ("commit " <> Types.tshow (Types.cwIndex walk + 1) <> "/" <> Types.tshow (length (Types.cwCommits walk))))
      Nothing -> Brick.emptyWidget
    stopSeg = case (Git.sourceOf (Git.AtPull pr editing), Types.stRebase st) of
      (Git.FromWorkingTree, Just rb) ->
        dot
          <+> Brick.withAttr
            (if Git.rebaseConflicted rb then Attrs.conflictAttr else Attrs.headerAttr)
            (Brick.txt ("\10227 stop " <> Git.rebaseProgress rb <> (if Git.rebaseConflicted rb then " \183 conflict" else "")))
      _ -> Brick.emptyWidget
  in
    Brick.withDefAttr Attrs.headerRebaseAttr . Brick.padRight Brick.Max $
      Brick.hBox $
        [ Brick.withAttr Attrs.headerFileAttr (Brick.txt (" #" <> Types.tshow (Git.prNumber pr) <> " " <> Git.prHeadBranch pr <> "\8594" <> Git.prBaseBranch pr))
        , walkSeg
        , stopSeg
        , dot
        , Brick.withAttr Attrs.guideAttr (Brick.txt chip)
        , endedSeg
        , dot
        , Brick.withAttr Attrs.rebaseShaAttr (Brick.txt (maybe "?" fst (Types.stHead st) <> "\8230" <> Maybe.fromMaybe "?" (Types.stBaseAt st)))
        ]
          ++ concatMap (\w -> [dot, w]) (localSegs st)
          ++ [Brick.padLeft Brick.Max (githubHalf st checksSeg)]

localSegs :: Types.St -> [Brick.Widget Types.Name]
localSegs st =
  let
    counted attr n label = if n == 0 then [] else [Brick.withAttr attr (Brick.txt (Types.tshow n <> " " <> label))]
    tree = case fmap Git.localTree (Types.stPullLocal st) of
      Just Git.DirtyTree -> [Brick.withAttr Attrs.questionMarkAttr (Brick.txt "\9679 uncommitted")]
      _ -> []
    unpushed = counted Attrs.questionMarkAttr (maybe 0 Git.localUnpushed (Types.stPullLocal st)) "unpushed"
    toSubmit = counted Attrs.noteInlineAttr (length (Submit.outgoing (WorkModel.remoteOf st) (Types.stWork st))) "to submit"
    proposed = counted Attrs.guideAttr (Threads.proposedComments st) "proposed"
  in
    tree ++ unpushed ++ toSubmit ++ proposed

githubHalf :: Types.St -> Brick.Widget Types.Name -> Brick.Widget Types.Name
githubHalf st checksSeg =
  let
    dot = Brick.withAttr Attrs.headerAttr (Brick.txt " \183 ")
    awaiting = case Threads.awaitingYou st of
      0 -> []
      n -> [Brick.withAttr Attrs.replyInlineAttr (Brick.txt (Types.tshow n <> " awaiting you"))]
    merge = case (Types.openPullState st, fmap PullPoll.snapshotMergeable (Types.ppSnapshot (Types.stPullPoll st))) of
      (Just GitHub.PullOpen, Just "MERGEABLE") -> [Brick.withAttr Attrs.headerOkAttr (Brick.txt "mergeable")]
      (Just GitHub.PullOpen, Just "CONFLICTING") -> [Brick.withAttr Attrs.conflictAttr (Brick.txt "conflicts")]
      _ -> []
    fresh = case PullAction.pullFreshness st of
      Nothing -> []
      Just PullAction.AwaitingFirstPoll -> [Brick.withAttr Attrs.hintAttr (Brick.txt "\8635 \8230")]
      Just (PullAction.SyncedAgo secs) -> [Brick.withAttr Attrs.hintAttr (Brick.txt ("\8635 " <> PullAction.shortAge secs))]
      Just (PullAction.StaleSince age reason) -> [Brick.withAttr Attrs.conflictAttr (Brick.txt (PullAction.staleText age <> " \183 " <> reason))]
    items = awaiting ++ [checksSeg] ++ merge ++ fresh
  in
    Brick.hBox (Brick.withAttr Attrs.hintAttr (Brick.txt "github ") : List.intersperse dot items ++ [Brick.txt " "])

-- The commit under review gets its own full-width bar during a rebase:
-- step, sha, and the whole subject line. Space c shows the full
-- message.
rebaseBar :: Git.RebaseStatus -> Brick.Widget Types.Name
rebaseBar rb =
  let
    conflictNote =
      if Git.rebaseConflicted rb
        then Brick.withAttr Attrs.conflictAttr (Brick.txt "  · conflict")
        else Brick.txt ""
    shaNote =
      if T.null (Git.rebaseSha rb)
        then Brick.txt ""
        else Brick.withAttr Attrs.rebaseShaAttr (Brick.txt (Git.rebaseSha rb)) <+> Brick.txt "  "
  in
    Brick.withDefAttr Attrs.headerRebaseAttr . Brick.padRight Brick.Max $
      Brick.hBox
        [ Brick.withAttr Attrs.headerAttr $
            Brick.txt (" \10227 commit " <> Git.rebaseProgress rb <> "  ")
        , shaNote
        , Brick.txt (Git.rebaseSubject rb)
        , conflictNote
        , Brick.withAttr Attrs.hintAttr (Brick.txt "   \9251c full message")
        ]

headerBar :: Types.St -> Brick.Widget Types.Name -> Brick.Widget Types.Name
headerBar st place =
  let
    lead = case Types.stTitleHost st of
      Types.HostShowsTitle -> []
      Types.HostHidesTitle ->
        [ Brick.withAttr Attrs.headerFileAttr (Brick.txt (" " <> Types.titleCrumb st))
        , Brick.withAttr Attrs.headerAttr (Brick.txt " \183")
        ]
    trailing = filter (not . T.null . fst) (fileSegs st ++ [generatedSeg st, rebaseSeg st, watchSeg st, busySeg st])
    shown = List.intersperse (Brick.withAttr Attrs.headerAttr (Brick.txt " \183 ")) (map snd trailing)
  in
    Brick.withDefAttr Attrs.headerAttr $
      Brick.hBox (lead ++ [place, Brick.txt "  ", Brick.hBox shown, Brick.txt " "])

generatedSeg :: Types.St -> (T.Text, Brick.Widget Types.Name)
generatedSeg st =
  case Types.generatedNotice st of
    Nothing -> ("", Brick.emptyWidget)
    Just notice -> seg Attrs.hintAttr notice

rebaseSeg :: Types.St -> (T.Text, Brick.Widget Types.Name)
rebaseSeg st =
  case Types.stRebase st of
    Nothing -> ("", Brick.emptyWidget)
    Just _ -> seg Attrs.headerRebaseAttr "rebasing"

seg :: Brick.AttrName -> T.Text -> (T.Text, Brick.Widget Types.Name)
seg attr label = (label, Brick.withAttr attr (Brick.txt label))

-- Somebody is waiting on this review. Worth saying, because the
-- alternative is flagging a line and wondering whether anyone is
-- listening — and because when it stops, nothing else would say so.
--
-- It breathes rather than sits still: a mark that never moves is one
-- you stop believing, and this one is a claim about right now.
watchSeg :: Types.St -> (T.Text, Brick.Widget Types.Name)
watchSeg st =
  let
    (waiting, working) = Types.stAttending st
    here = Types.repoText st
    mine
      | here `elem` waiting = Just (Widgets.throbGlyph (Types.stThrob st), "watching")
      | here `elem` working = Just (Widgets.busyGlyph (Types.stThrob st), "working")
      | otherwise = Nothing
  in
    case mine of
      Nothing -> ("", Brick.emptyWidget)
      Just (glyph, label) -> glyphSeg glyph label

busySeg :: Types.St -> (T.Text, Brick.Widget Types.Name)
busySeg st =
  case Types.stBusy st of
    [] -> ("", Brick.emptyWidget)
    (label : _) -> glyphSeg (Widgets.busyGlyph (Types.stThrob st)) label

glyphSeg :: T.Text -> T.Text -> (T.Text, Brick.Widget Types.Name)
glyphSeg glyph label =
  ( label
  , Brick.hBox
      [ Brick.withAttr Attrs.watchingAttr (Brick.txt glyph)
      , Brick.withAttr Attrs.headerAttr (Brick.txt (" " <> label))
      ]
  )

fileSegs :: Types.St -> [(T.Text, Brick.Widget Types.Name)]
fileSegs st =
  case Types.currentFileMay st of
    Nothing -> [seg Attrs.headerAttr "all clear"]
    Just fv -> fileHeader st fv

fileHeader :: Types.St -> Types.FileView -> [(T.Text, Brick.Widget Types.Name)]
fileHeader st fv =
  let
    rs = Types.fvRuns fv
    h = Types.clampH rs (Types.stCurH st)
    shownH = if null rs then 0 else h + 1
    fileCount =
      if length (Types.stFiles st) > 1
        then [seg Attrs.headerCountAttr ("file " <> Types.tshow (Types.stCurF st + 1) <> "/" <> Types.tshow (length (Types.stFiles st)))]
        else []
    doneBadge = case Types.safeIdx rs h of
      Just r
        | not (Verdict.runPending (Types.stVerdicts st) r) ->
            [seg Attrs.headerOkAttr "\10003 done"]
      _ -> []
    -- no working copy behind this screen: what is on it is the
    -- file as it was, every line of it on its way out
    deletedSeg =
      if Types.fvDeleted fv
        then [seg Attrs.removedMarkAttr "deleted"]
        else []
    -- a filtered session hides hunks; say so, or an empty-looking
    -- tray reads as a finished review
    walkSeg = case Types.stWalk st of
      Types.WalkUnresolved -> [seg Attrs.headerRebaseAttr "unresolved only"]
      Types.WalkTour -> [seg Attrs.headerRebaseAttr (tourPosition st)]
      _ -> []
    floorSeg = case Types.stImportanceFloor st of
      _ | Types.stWalk st == Types.WalkTour -> []
      Types.AtLeast level
        | level == maxBound -> [seg Attrs.headerRebaseAttr (Store.importanceText level <> " only")]
        | otherwise -> [seg Attrs.headerRebaseAttr (Store.importanceText level <> "+ only")]
      Types.AnyImportance -> []
    followSeg = case Types.stFollow st of
      Types.FollowEdits -> [seg Attrs.headerRebaseAttr "following edits"]
      Types.FollowOff -> []
    wrapSeg =
      if Types.stSoftWrap st
        then [seg Attrs.headerRebaseAttr "wrap"]
        else []
    levelSeg = case Types.safeIdx rs h >>= Verdict.runImportance st of
      Just level -> [seg (Attrs.importanceAttr level) (T.singleton (Verdict.importanceGlyph level) <> " " <> Store.importanceText level)]
      Nothing -> []
  in
    deletedSeg
      ++ walkSeg
      ++ floorSeg
      ++ followSeg
      ++ wrapSeg
      ++ levelSeg
      ++ [seg Attrs.headerCountAttr ("hunk " <> Types.tshow shownH <> "/" <> Types.tshow (length rs))]
      ++ fileCount
      ++ [seg Attrs.headerCountAttr (pendingSeg st fv)]
      ++ doneBadge

-- The tour's own bar, under the git bar for as long as the walk follows
-- a tour: which stop this is, where in the stop the cursor sits, and
-- the stop's note, so the trail stays visible on every hunk of a stop
-- and not only on the one that carries the note.
tourBar :: Types.St -> Maybe (Brick.Widget Types.Name)
tourBar st =
  case (Types.stWalk st, Types.stTour st) of
    (Types.WalkTour, steps@(_ : _)) ->
      let
        here = (Types.stCurF st, Types.clampH (Types.fvRuns (Types.currentFile st)) (Types.stCurH st))
        total = Types.tshow (length steps)
        text = case Tour.stepPosition st here of
          Just (i, j, size) ->
            let
              step = Types.safeIdx steps i
              title = maybe "" ("  \183  " <>) (step >>= Store.tourTitle)
              stop = Maybe.fromMaybe "" (fmap stepLead step)
              within = if size > 1 then "  \183  hunk " <> Types.tshow (j + 1) <> "/" <> Types.tshow size <> " of this stop" else ""
            in
              " \9656 stop " <> Types.tshow (i + 1) <> "/" <> total <> title <> within <> "  \183  " <> stop
          Nothing
            | null (Tour.tourOrder st) ->
                " \9656 tour of " <> total <> " stops  \183  none of its hunks are in this view any more"
            | otherwise ->
                " \9656 tour of " <> total <> " stops  \183  off the trail \8212 :tour returns to it, ] goes to the first stop"
        playing = case Types.stTourPlay st of
          Just p -> " \9654 playing " <> Types.tshow (Types.tpPlayed p) <> "/" <> Types.tshow (Types.tpTotal p) <> " \183 Esc stops \183"
          Nothing -> ""
      in
        Just (Brick.withDefAttr Attrs.guideAttr (Brick.padRight Brick.Max (Brick.txt (playing <> text))))
    _ -> Nothing

claudeBar :: Types.St -> Maybe (Brick.Widget Types.Name)
claudeBar st =
  let
    said command outcome = " \8618 Claude ran :" <> command <> (if T.null outcome then "" else "  \183  " <> outcome)
    text = case (Types.stClaudeLine st, Types.stConfirm st) of
      (Just (Types.ClaudeRan command outcome _), _) -> Just (said command outcome)
      (Just (Types.ClaudeOffers command), Just _) -> Just (" \8618 Claude asks to run :" <> command)
      (Just (Types.ClaudeOffers command), Nothing) -> Just (" \8618 Claude asks to run :" <> command <> "  \183  you will be asked once you are free")
      (Nothing, _) -> Nothing
  in
    fmap (Brick.withDefAttr Attrs.guideAttr . Brick.padRight Brick.Max . Brick.txt) text

stepLead :: Store.TourStep -> T.Text
stepLead step = Maybe.fromMaybe "" (Maybe.listToMaybe (T.lines (Store.tourNote step)))

tourPosition :: Types.St -> T.Text
tourPosition st =
  let
    here = (Types.stCurF st, Types.clampH (Types.fvRuns (Types.currentFile st)) (Types.stCurH st))
    total = Types.tshow (length (Types.stTour st))
  in
    case Tour.stepPosition st here of
      Just (i, j, size)
        | size > 1 -> "tour " <> Types.tshow (i + 1) <> "/" <> total <> " · " <> Types.tshow (j + 1) <> "/" <> Types.tshow size
        | otherwise -> "tour " <> Types.tshow (i + 1) <> "/" <> total
      Nothing -> "tour · " <> total <> " steps"

pendingSeg :: Types.St -> Types.FileView -> T.Text
pendingSeg st fv =
  let
    pendingAll = sum (map Types.fvPending (Types.stFiles st))
  in
    if length (Types.stFiles st) > 1
      then
        Types.tshow (Types.fvPending fv)
          <> " pending here · "
          <> Types.tshow pendingAll
          <> " overall"
      else Types.tshow pendingAll <> " pending"

{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

module Remax.UI.Model.Nav
  ( withEd
  , matchRun
  , currentRunOf
  , setEd
  , publishCopy
  , pullClipboard
  , park
  , parkM
  , scrollHunkIntoView
  , scrollTrayToCurrent
  , withCursorHeld
  , renderedDelta
  , RunStep (..)
  , planRun
  , takeRun
  , selectedChanges
  , selectedRuns
  , nextUnvisitedRow
  , runChanges
  , hunkUnderCursor
  , parkAnchor
  , visitHunk
  , visitAnchor
  , landOnTour
  , jumpToAnchor
  , parkOnLine
  , gotoLine
  , followable
  , reviewerFree
  , followTo
  , setCurrentHunkHere
  , selectCurrentHunk
  , HunkSelection (..)
  , trySelectCurrentHunk
  , bodyRowLayout
  ) where

import Brick qualified as Brick
import Control.Monad qualified as Monad
import Control.Monad.IO.Class qualified as MonadIO
import Control.Monad.State qualified as State
import Data.List qualified as List
import Data.List.NonEmpty qualified as NEL
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Ord qualified as Ord
import Data.Set qualified as Set
import Data.Text qualified as T
import Graphics.Vty qualified as V
import Remax.Clipboard qualified as Clipboard
import Remax.Config qualified as Config
import Remax.DiffModel qualified as DiffModel
import Remax.Modal qualified as Modal
import Remax.SoftWrap qualified as SoftWrap
import Remax.Store qualified as Store
import Remax.UI.Core.Anchor qualified as Anchor
import Remax.UI.Core.Threads qualified as Threads
import Remax.UI.Core.Tour qualified as Tour
import Remax.UI.Core.Types qualified as Types
import Remax.UI.Core.Verdict qualified as Verdict
import Remax.UI.Core.View qualified as View
import Remax.UI.Model.Tray qualified as TrayModel
import Remax.Zipper qualified as Z

withEd :: Modal.EdState -> Types.FileView -> Types.FileView
withEd ed fv = fv {Types.fvEd = ed}

-- Which run in the rebuilt list is "the same hunk" as before: the one
-- sharing the most content keys, ties and misses settled by anchor
-- proximity. Content keys make this survive hunks appearing, vanishing,
-- and reshaping above the current one.
matchRun :: Maybe DiffModel.Run -> [DiffModel.Run] -> Int
matchRun mOld runs =
  case (mOld, runs) of
    (_, []) -> 0
    (Nothing, _) -> 0
    (Just old, _) ->
      let
        keySet = Set.fromList (DiffModel.runKeys old)
        score (ix, r) =
          ( length (filter (`Set.member` keySet) (DiffModel.runKeys r))
          , negate (abs (DiffModel.runAnchor r - DiffModel.runAnchor old))
          , ix
          )
        scored = map score (zip [0 :: Int ..] runs)
        (bestScore, _, bestIx) =
          List.maximumBy (Ord.comparing (\(sc, prox, _) -> (sc, prox))) scored
        (_, _, nearIx) =
          List.maximumBy (Ord.comparing (\(_, prox, _) -> prox)) scored
      in
        if bestScore > 0 then bestIx else nearIx

currentRunOf :: Types.St -> Int -> Maybe DiffModel.Run
currentRunOf st i = do
  fv <- Types.safeIdx (Types.stFiles st) i
  let
    rs = Types.fvRuns fv
  Types.safeIdx rs (Types.clampH rs (Types.stCurH st))

setEd :: Int -> Modal.EdState -> Brick.EventM Types.Name Types.St ()
setEd i ed = do
  State.modify (\s -> Verdict.updateFile i (withEd (ed {Modal.edCopied = False})) s {Types.stKill = Modal.edKill ed})
  publishCopy ed

-- Every keymap's copy lands in the same slot, so this is the one place
-- the system clipboard has to be told: whatever was just deliberately
-- copied goes out. Deletes never set the flag, so pulling a line out of
-- a file cannot clobber what you copied from somewhere else.
publishCopy :: Modal.EdState -> Brick.EventM Types.Name Types.St ()
publishCopy ed = do
  st <- State.get
  let
    copied = Modal.edKill ed
  Monad.when (Modal.edCopied ed && not (T.null copied) && copied /= Types.stClipSent st) $ do
    vty <- Brick.getVtyHandle
    ok <-
      MonadIO.liftIO
        (Clipboard.writeClipboard (Types.stClip st) (V.outputByteBuffer (V.outputIface vty)) copied)
    Monad.when ok (State.modify (\s -> s {Types.stClipSent = copied}))

-- The other direction, run just before a paste: if the clipboard holds
-- something remax did not put there, that is what you meant to paste.
-- Text arriving from outside carries its own line-wise sense — a copy of
-- whole lines ends in a newline, which is exactly what makes p put them
-- on their own lines.
pullClipboard :: Brick.EventM Types.Name Types.St ()
pullClipboard = do
  st <- State.get
  arrived <- MonadIO.liftIO (Clipboard.readClipboard (Types.stClip st))
  case arrived of
    Just text
      | not (T.null text)
      , text /= Types.stClipSent st ->
          State.modify (\s -> s {Types.stKill = text, Types.stClipSent = text})
    _ -> pure ()

park :: Int -> Int -> Types.St -> Types.St
park f h st =
  case Types.safeIdx (Types.stFiles st) f of
    Nothing -> st
    Just fv
      | f /= Types.stCurF st ->
          case Types.currentFileMay st of
            Just prev ->
              parkGo f h (st {Types.stAltFile = Just (Types.fvPath prev, Types.stCurH st)}) fv
            Nothing -> parkGo f h st fv
    Just fv -> parkGo f h st fv

parkGo :: Int -> Int -> Types.St -> Types.FileView -> Types.St
parkGo f h st fv =
  let
    rs = Types.fvRuns fv
    clamped = Types.clampH rs h
    parked = st {Types.stCurF = f, Types.stCurH = clamped}
    -- land on the first line still needing attention, not merely
    -- the top of the hunk
    target r =
      Maybe.fromMaybe (DiffModel.runAnchor r) (firstUnacceptedRow st fv clamped)
    moveTo r v =
      v
        { Types.fvEd = View.selectRow (target r) (Types.fvEd v)
        }
  in
    case Types.safeIdx rs clamped of
      Nothing -> parked
      Just r -> Verdict.updateFile f (moveTo r) parked

-- The buffer row of the first line in a run whose verdict is not
-- Reviewed (removed lines borrow the row they rest before).
firstUnacceptedRow :: Types.St -> Types.FileView -> Int -> Maybe Int
firstUnacceptedRow st fv h =
  let
    rows = Types.fvRows fv
    points = View.restingPoints fv
    unaccepted (row, point) = do
      k <- DiffModel.rKey row
      if DiffModel.rRunIx row == Just h && Map.lookup k (Types.stVerdicts st) /= Just Store.Reviewed
        then Just (Maybe.fromMaybe point (DiffModel.rNewRow row))
        else Nothing
  in
    case Maybe.mapMaybe unaccepted (zip rows points) of
      (r : _) -> Just r
      [] -> Nothing

nextUnvisitedRow :: Types.St -> Types.FileView -> Int -> Int -> Maybe Int
nextUnvisitedRow st fv h after =
  let
    unvisited (row, point) = do
      k <- DiffModel.rKey row
      if DiffModel.rRunIx row == Just h && Map.notMember k (Types.stVerdicts st)
        then Just (Maybe.fromMaybe point (DiffModel.rNewRow row))
        else Nothing
    candidates = Maybe.mapMaybe unvisited (zip (Types.fvRows fv) (View.restingPoints fv))
  in
    Maybe.listToMaybe (filter (> after) candidates ++ candidates)

-- park, then ask the viewport to frame the whole hunk.
parkM :: Int -> Int -> Brick.EventM Types.Name Types.St ()
parkM f h = do
  State.modify (park f h)
  scrollHunkIntoView

-- Frame the current hunk: centered when it fits, top-aligned with a
-- small margin when it is taller than the screen, so as much of it as
-- possible is on screen rather than just its anchor line at the edge.
scrollHunkIntoView :: Brick.EventM Types.Name Types.St ()
scrollHunkIntoView = do
  st <- State.get
  case Types.currentFileMay st of
    Nothing -> pure ()
    Just fv -> scrollHunkIntoViewOf fv

scrollHunkIntoViewOf :: Types.FileView -> Brick.EventM Types.Name Types.St ()
scrollHunkIntoViewOf fv = do
  st <- State.get
  mvp <- Brick.lookupViewport Types.BodyVP
  screenRows <- View.terminalRows
  let
    rs = Types.fvRuns fv
    h = Types.clampH rs (Types.stCurH st)
    inCurrentRun (_, row) = DiffModel.rRunIx row == Just h
    runItems = filter inCurrentRun (zip [0 :: Int ..] (Types.fvRows fv))
    runRows = map fst runItems
  case (mvp, runRows) of
    (Just vp, (start : _)) -> do
      let
        wrapOpts = View.bodyWrapOpts st (fst (Brick._vpSize vp)) fv
        len = sum (map (View.rowScreenHeight wrapOpts . snd) runItems)
        vpH = snd (Brick._vpSize vp)
        -- the body draws from its window's first row, so the viewport's
        -- coordinates are relative to that same origin. A jump can land
        -- anywhere, so the window is moved with it and written back here
        -- rather than left for the drift check to discover.
        origin = snd (View.bodyWindow screenRows st fv)
        renderStart = renderedLine st vp fv origin start
        top =
          if len + 4 >= vpH
            then max 0 (renderStart - 2)
            else max 0 (renderStart - ((vpH - len) `div` 2))
      State.modify (Verdict.updateFile (Types.stCurF st) (\f -> f {Types.fvOrigin = origin}))
      Brick.setTop (Brick.viewportScroll Types.BodyVP) top
    _ -> pure ()
  -- follow in the tray too — an explicit scroll on hunk jumps only, so
  -- manual tray scrolling is never fought over
  scrollTrayToCurrent

renderedLine :: Types.St -> Brick.Viewport -> Types.FileView -> Int -> Int -> Int
renderedLine st vp fv origin out =
  let
    noteRoom = View.noteTextWidth (fst (Brick._vpSize vp)) fv
    wrapOpts = View.bodyWrapOpts st (fst (Brick._vpSize vp)) fv
    rowsIn = max 0 (out - origin)
  in
    -- best-effort correction for virtual note rows rendered above
    -- the row (exact when the render window covers them)
    sum (map (View.rowScreenHeight wrapOpts) (take rowsIn (drop origin (Types.fvRows fv))))
      + sum (map (Threads.rowLineCount st noteRoom . Anchor.conversationsAt st fv) [origin .. origin + rowsIn - 1])
      + sum (map length (take (rowsIn + 1) (drop origin (View.shownGuideLines noteRoom st (Types.fvRows fv)))))

renderedDelta :: Types.St -> Brick.Viewport -> Types.FileView -> Int -> Int -> Int
renderedDelta st vp fv oldOrigin newOrigin =
  if newOrigin >= oldOrigin
    then blockOffset st vp fv oldOrigin newOrigin
    else negate (blockOffset st vp fv newOrigin oldOrigin)

blockOffset :: Types.St -> Brick.Viewport -> Types.FileView -> Int -> Int -> Int
blockOffset st vp fv lo hi =
  let
    noteRoom = View.noteTextWidth (fst (Brick._vpSize vp)) fv
    wrapOpts = View.bodyWrapOpts st (fst (Brick._vpSize vp)) fv
    count = max 0 (hi - lo)
  in
    sum (map (View.rowScreenHeight wrapOpts) (take count (drop lo (Types.fvRows fv))))
      + sum (map (Threads.rowLineCount st noteRoom . Anchor.conversationsAt st fv) [lo .. hi - 1])
      + sum (map length (take count (drop lo (View.shownGuideLines noteRoom st (Types.fvRows fv)))))

newtype ScreenOffset = ScreenOffset {screenOffsetLines :: Int}

withCursorHeld :: Brick.EventM Types.Name Types.St a -> Brick.EventM Types.Name Types.St a
withCursorHeld action = do
  before <- State.get
  held <- cursorScreenOffset
  result <- action
  after <- State.get
  let
    pathOf st = fmap Types.fvPath (Types.currentFileMay st)
  Monad.when (pathOf before == pathOf after) (Monad.mapM_ holdCursorAt held)
  pure result

cursorScreenOffset :: Brick.EventM Types.Name Types.St (Maybe ScreenOffset)
cursorScreenOffset = do
  st <- State.get
  mvp <- Brick.lookupViewport Types.BodyVP
  screenRows <- View.terminalRows
  pure $ do
    fv <- Types.currentFileMay st
    vp <- mvp
    let
      cursorOut = fst (View.bodyWindow screenRows st fv)
    Just (ScreenOffset (renderedLine st vp fv (Types.fvOrigin fv) cursorOut + cursorSubRowAt st vp fv cursorOut - Brick._vpTop vp))

cursorSubRowAt :: Types.St -> Brick.Viewport -> Types.FileView -> Int -> Int
cursorSubRowAt st vp fv cursorOut =
  let
    onCursorLine =
      (Types.safeIdx (Types.fvRows fv) cursorOut >>= DiffModel.rNewRow) == Just (fst (Modal.cursorRC (Types.fvEd fv)))
    inlineNoteOpen =
      case fmap (View.popupPlacement st) (Types.stNotePopup st) of
        Just (View.Inline _) -> True
        _ -> False
  in
    if inlineNoteOpen || not onCursorLine
      then 0
      else View.cursorSubRow (View.bodyWrapOpts st (fst (Brick._vpSize vp)) fv) fv

holdCursorAt :: ScreenOffset -> Brick.EventM Types.Name Types.St ()
holdCursorAt offset = do
  st <- State.get
  mvp <- Brick.lookupViewport Types.BodyVP
  screenRows <- View.terminalRows
  case (Types.currentFileMay st, mvp) of
    (Just fv, Just vp) -> do
      let
        (cursorOut, origin) = View.bodyWindow screenRows st fv
        lastLine = max 0 (snd (Brick._vpSize vp) - 1)
        kept = max 0 (min lastLine (screenOffsetLines offset))
      State.modify (Verdict.updateFile (Types.stCurF st) (\f -> f {Types.fvOrigin = origin}))
      Brick.setTop (Brick.viewportScroll Types.BodyVP) (max 0 (renderedLine st vp fv origin cursorOut + cursorSubRowAt st vp fv cursorOut - kept))
    _ -> pure ()

-- Center the tray on the current hunk's entry. Also needed whenever the
-- entry list reshapes under the viewport (the pending filter toggling),
-- or the scroll position strands past the shrunken content.
scrollTrayToCurrent :: Brick.EventM Types.Name Types.St ()
scrollTrayToCurrent = do
  st <- State.get
  mtvp <- Brick.lookupViewport Types.TrayVP
  case mtvp of
    Just tvp ->
      Brick.setTop
        (Brick.viewportScroll Types.TrayVP)
        (max 0 (TrayModel.trayCurrentRow st - (snd (Brick._vpSize tvp) `div` 2)))
    Nothing -> pure ()

data RunStep
  = RunTo (Int, Int)
  | RunWraps (Int, Int)
  | RunEmpty T.Text

-- Walk hunks in (file, hunk) order, wrapping; with pending-only mode on,
-- hunks that already have verdicts are skipped entirely, and the
-- code/comment filter skips whichever kind you are not reading.
planRun :: Types.St -> Int -> RunStep
planRun st d =
  let
    eligible (_, r) = Verdict.walkAllows st r
    pairs = case Types.stWalk st of
      Types.WalkTour -> Tour.tourOrder st
      _ -> map fst (filter eligible (Verdict.allRunsInOrder st))
    here =
      ( Types.stCurF st
      , Types.clampH (Types.fvRuns (Types.currentFile st)) (Types.stCurH st)
      )
    -- name whichever filter emptied the list, so an empty walk is never
    -- mistaken for a finished review
    walkEmpty = case Types.stWalk st of
      Types.WalkUnresolved -> "nothing outstanding"
      Types.WalkTour -> "no tour steps here"
      _ -> "no pending hunks left"
    emptyMsg = case (Types.stWalk st, Types.stImportanceFloor st) of
      (Types.WalkTour, _) -> walkEmpty
      (_, Types.AnyImportance) -> walkEmpty
      (_, Types.AtLeast level) -> walkEmpty <> " among hunks shown at " <> Store.importanceText level <> " importance or above"
  in
    case (NEL.nonEmpty pairs, Types.stWalk st) of
      (Nothing, _) -> RunEmpty emptyMsg
      (Just _, Types.WalkTour) -> RunTo (stepAlong pairs here d)
      (Just found, _) -> stepPast found here d

takeRun :: RunStep -> Brick.EventM Types.Name Types.St ()
takeRun step =
  case step of
    RunEmpty msg -> State.modify (\s -> s {Types.stMsg = msg})
    RunTo target -> landRun target
    RunWraps target -> landRun target

landRun :: (Int, Int) -> Brick.EventM Types.Name Types.St ()
landRun target = do
  st <- State.get
  parkAnchor (fst target) (snd target)
  Monad.when (Types.stWalk st == Types.WalkTour) $
    State.modify (\s -> s {Types.stTourLast = Just target})

stepPast :: NEL.NonEmpty (Int, Int) -> (Int, Int) -> Int -> RunStep
stepPast pairs here d =
  let
    after = NEL.filter (> here) pairs
    before = NEL.filter (< here) pairs
  in
    if d > 0
      then maybe (RunWraps (NEL.head pairs)) RunTo (Maybe.listToMaybe after)
      else maybe (RunWraps (NEL.last pairs)) RunTo (Maybe.listToMaybe (reverse before))

stepAlong :: [(Int, Int)] -> (Int, Int) -> Int -> (Int, Int)
stepAlong pairs here d =
  let
    n = length pairs
    at i = Maybe.fromMaybe here (Types.safeIdx pairs (i `mod` n))
  in
    case List.elemIndex here pairs of
      Just i -> at (i + d)
      Nothing -> if d > 0 then at 0 else at (n - 1)

-- Changed lines within a buffer-row span, as (key, marked line, 1-based
-- position) triples. A removed line has no buffer row of its own; it
-- counts when the row it now sits before falls inside the span, and
-- borrows that row's position.
selectedChanges :: Bool -> Types.FileView -> Int -> Int -> [(T.Text, T.Text, Int)]
selectedChanges withRemarks fv lo hi =
  let
    rows = Types.fvRows fv
    points = View.restingPoints fv
    inSpan row point = case DiffModel.rNewRow row of
      Just nr -> nr >= lo && nr <= hi
      Nothing -> point >= lo && point <= hi
    pick (row, point) = do
      k <-
        if DiffModel.rMark row == ' '
          then if withRemarks then DiffModel.rRemarkKey row else Nothing
          else DiffModel.rKey row
      if inSpan row point
        then Just (k, T.cons (DiffModel.rMark row) (DiffModel.rText row), Maybe.fromMaybe point (DiffModel.rNewRow row) + 1)
        else Nothing
  in
    Maybe.mapMaybe pick (zip rows points)

-- Which hunks a line span actually touches, by the same reckoning
-- selectedChanges uses — a removed line counts against the buffer row it
-- now rests before, so a deletion is selectable at all.
selectedRuns :: Types.FileView -> Int -> Int -> Set.Set Int
selectedRuns fv lo hi =
  let
    rows = Types.fvRows fv
    points = View.restingPoints fv
    inSpan row point = case DiffModel.rNewRow row of
      Just nr -> nr >= lo && nr <= hi
      Nothing -> point >= lo && point <= hi
    pick (row, point) = if inSpan row point then DiffModel.rRunIx row else Nothing
  in
    Set.fromList (Maybe.mapMaybe pick (zip rows points))

-- Every changed line of one run, same shape as selectedChanges.
runChanges :: Types.FileView -> Int -> [(T.Text, T.Text, Int)]
runChanges fv h =
  let
    rows = Types.fvRows fv
    points = View.restingPoints fv
    pick (row, point) = do
      k <- DiffModel.rKey row
      if DiffModel.rRunIx row == Just h
        then Just (k, T.cons (DiffModel.rMark row) (DiffModel.rText row), Maybe.fromMaybe point (DiffModel.rNewRow row) + 1)
        else Nothing
  in
    Maybe.mapMaybe pick (zip rows points)

hunkUnderCursor :: Types.St -> Maybe Int
hunkUnderCursor st = do
  fv <- Types.currentFileMay st
  let
    (cur, _) = Modal.cursorRC (Types.fvEd fv)
    resting = View.rowRestPoints fv
    directHit (row, _) =
      if DiffModel.rNewRow row == Just cur then DiffModel.rRunIx row else Nothing
    restingHit (row, point) =
      if DiffModel.rNewRow row == Nothing && point == cur then DiffModel.rRunIx row else Nothing
    -- Several delete-only hunks can rest at one line — an all-removed
    -- file rests every one of them at line 0 — and then the cursor
    -- cannot say which is meant. The hunk under review is the honest
    -- answer: it is the one ] and [ moved to and the one the bar marks.
    restingOn = Maybe.mapMaybe restingHit resting
    onReview = Types.clampH (Types.fvRuns fv) (Types.stCurH st)
  case Maybe.mapMaybe directHit resting of
    (h : _) -> Just h
    [] ->
      case List.find (== onReview) restingOn of
        Just h -> Just h
        Nothing -> Maybe.listToMaybe restingOn

-- Review-flow navigation parks AND drops the review anchor there, so '
-- can always come back; investigation moves (pickers, grep, ga, open)
-- park without touching it.
parkAnchor :: Int -> Int -> Brick.EventM Types.Name Types.St ()
parkAnchor f h = do
  parkM f h
  st <- State.get
  case Types.currentFileMay st of
    Just fv ->
      State.modify $ \s -> s {Types.stAnchor = Just (Types.anchorAt fv (Types.stCurH st))}
    Nothing -> pure ()

visitHunk :: Int -> Int -> Brick.EventM Types.Name Types.St ()
visitHunk f h = do
  State.modify Types.hidePullView
  parkM f h

landOnTour :: T.Text -> (Int, Int) -> Brick.EventM Types.Name Types.St ()
landOnTour said (f, h) = do
  State.modify (\s -> s {Types.stWalk = Types.WalkTour, Types.stTourLast = Just (f, h)})
  visitAnchor f h
  scrollTrayToCurrent
  Types.setMsg said

visitAnchor :: Int -> Int -> Brick.EventM Types.Name Types.St ()
visitAnchor f h = do
  State.modify Types.hidePullView
  parkAnchor f h

-- ': jump back to the hunk under review, wherever the investigation
-- wandered — across files included. With no anchor yet, it reframes
-- the current hunk as before.
jumpToAnchor :: Brick.EventM Types.Name Types.St ()
jumpToAnchor = do
  st <- State.get
  case Types.stAnchor st of
    Just an ->
      case anchorTarget st an of
        Just (f, h) -> do
          visitHunk f h
          Types.setMsg "back at the hunk under review"
        Nothing -> Types.setMsg ("anchored file left the session: " <> T.pack (Types.anPath an))
    Nothing -> visitHunk (Types.stCurF st) (Types.stCurH st)

anchorTarget :: Types.St -> Types.Anchor -> Maybe (Int, Int)
anchorTarget st an = do
  (f, fv) <- List.find ((== Types.anPath an) . Types.fvPath . snd) (zip [0 ..] (Types.stFiles st))
  pure (f, Types.anchorHunkIn an fv)

parkOnLine :: Types.Anchor -> Types.LineMark -> Brick.EventM Types.Name Types.St ()
parkOnLine an mark = do
  st <- State.get
  case anchorTarget st an of
    Nothing -> Types.setMsg ("no longer in the change set: " <> T.pack (Types.anPath an))
    Just (f, h) -> do
      visitHunk f h
      parked <- State.get
      Monad.forM_ (Types.safeIdx (Types.stFiles parked) f) $ \fv ->
        Monad.forM_ (markedRow fv mark) (setEd f . placeAt (Types.fvEd fv) (Types.lmSpan mark))

markedRow :: Types.FileView -> Types.LineMark -> Maybe Int
markedRow fv mark =
  fmap View.rowAt (List.find ((== Just (Types.lmKey mark)) . DiffModel.rKey . fst) (View.rowRestPoints fv))

placeAt :: Modal.EdState -> Maybe (Int, Int) -> Int -> Modal.EdState
placeAt ed found row =
  case found of
    Just (col, len) ->
      ed
        { Modal.edZipper = Z.moveCursor (row, col + max 1 len - 1) (Modal.edZipper ed)
        , Modal.edSelAnchor = Just (row, col)
        , Modal.edSelKind = Modal.CharSel
        , Modal.edWantCol = Nothing
        }
    Nothing ->
      ed
        { Modal.edZipper = Z.moveCursor (row, 0) (Modal.edZipper ed)
        , Modal.edSelAnchor = Nothing
        , Modal.edWantCol = Nothing
        }

-- :N — park the cursor on line N of the current file, 1-based.
-- Z.moveCursor clamps, so :0 lands on the first line and a number past
-- the end lands on the last. This is an investigation move: the '
-- anchor and the hunk under review both stay where they are.
gotoLine :: Int -> Brick.EventM Types.Name Types.St ()
gotoLine n = do
  st <- State.get
  case Types.currentFileMay st of
    Nothing -> Types.setMsg "no file on screen"
    Just fv -> do
      let
        ed = Types.fvEd fv
        move = Z.moveCursor (n - 1, 0)
      State.modify Types.hidePullView
      setEd (Types.stCurF st) $
        if Config.cfgKeys (Types.stConfig st) == Config.KeysEmacs
          -- emacs: point moves, the mark stays, so the region grows
          then ed {Modal.edZipper = move (Modal.edZipper ed), Modal.edInsertEntry = Nothing, Modal.edWantCol = Nothing}
          else Modal.plainMove move ed

followable :: Types.St -> Bool
followable st = Types.stFollow st == Types.FollowEdits && reviewerFree st

reviewerFree :: Types.St -> Bool
reviewerFree st =
  let
    inserting = maybe False ((== Modal.Insert) . Modal.edMode . Types.fvEd) (Types.currentFileMay st)
    nothingOpen =
      Maybe.isNothing (Types.stPrompt st)
        && Maybe.isNothing (Types.stPicker st)
        && Maybe.isNothing (Types.stNotePopup st)
        && Maybe.isNothing (Types.stInbox st)
        && Maybe.isNothing (Types.stTourOverview st)
        && Maybe.isNothing (Types.stSubmit st)
        && Maybe.isNothing (Types.stTree st)
        && Maybe.isNothing (Types.stConfirm st)
        && Maybe.isNothing (Types.stCiting st)
        && Maybe.isNothing (Types.stReacting st)
        && Maybe.isNothing (Types.stInfoPopup st)
        && not (Types.stSpace st)
        && not (Types.stHelp st)
  in
    nothingOpen && not inserting

followTo :: Int -> Int -> Brick.EventM Types.Name Types.St ()
followTo f line = do
  visitHunk f 0
  gotoLine (line + 1)
  st <- State.get
  Monad.forM_ (hunkUnderCursor st) (\h -> State.modify (\s -> s {Types.stCurH = h}))

-- Space h: make the hunk the cursor is standing in the current one —
-- the current hunk being what a selection-less X, ! or ? acts on, and
-- what ' comes home to. The deliberate counterpart of ': that one goes
-- back to where you were reviewing, this one says review here instead.
setCurrentHunkHere :: Brick.EventM Types.Name Types.St ()
setCurrentHunkHere = do
  st <- State.get
  case hunkUnderCursor st of
    Nothing -> Types.setMsg "cursor isn't in a hunk"
    Just h -> do
      State.modify (\s -> s {Types.stCurH = h, Types.stMsg = " "})
      moved <- State.get
      case Types.currentFileMay moved of
        Just fv -> State.modify (\s -> s {Types.stAnchor = Just (Types.anchorAt fv h)})
        Nothing -> pure ()

data HunkSelection = HunkSelected | HunkNotSelected

selectCurrentHunk :: Brick.EventM Types.Name Types.St ()
selectCurrentHunk = Monad.void trySelectCurrentHunk

trySelectCurrentHunk :: Brick.EventM Types.Name Types.St HunkSelection
trySelectCurrentHunk = do
  st <- State.get
  let
    fv = Types.currentFile st
    inCurrentRun row =
      DiffModel.rRunIx row == Just (Types.clampH (Types.fvRuns fv) (Types.stCurH st))
    hunkRows = Maybe.mapMaybe DiffModel.rNewRow (filter inCurrentRun (Types.fvRows fv))
    -- a delete-only hunk has no buffer rows of its own; its span is the
    -- anchor line the deletion sits at
    pickSpan =
      case (hunkRows, currentRunOf st (Types.stCurF st)) of
        ((first : rest), _) ->
          case reverse (first : rest) of
            (lastRow : _) -> Just (first, lastRow)
            [] -> Nothing
        ([], Just r) -> Just (DiffModel.runAnchor r, DiffModel.runAnchor r)
        _ -> Nothing
  if hunkUnderCursor st /= Just (Types.clampH (Types.fvRuns fv) (Types.stCurH st))
    then do
      Types.setMsg "cursor isn't in the current hunk — Space h makes this one current"
      pure HunkNotSelected
    else case pickSpan of
      Nothing -> pure HunkNotSelected
      Just (first, lastRow) -> do
        let
          ed = Types.fvEd fv
          selected =
            ed
              { Modal.edZipper = Z.moveCursor (lastRow, 0) (Modal.edZipper ed)
              , Modal.edSelAnchor = Just (first, 0)
              , Modal.edSelKind = Modal.LineSel
              , Modal.edWantCol = Nothing
              }
        setEd (Types.stCurF st) selected
        pure HunkSelected

bodyRowLayout :: Types.St -> Types.FileView -> Brick.EventM Types.Name Types.St SoftWrap.RowLayout
bodyRowLayout st fv =
  if Types.stSoftWrap st
    then do
      mvp <- Brick.lookupViewport Types.BodyVP
      columns <- View.terminalColumns
      let
        trayWidth =
          if Types.stTray st && not (null (Types.stFiles st))
            then TrayModel.trayWidth
            else 0
        paneWidth = case mvp of
          Just vp | fst (Brick._vpSize vp) > 0 -> fst (Brick._vpSize vp)
          _ -> max 1 (columns - trayWidth)
        screenLines =
          if Types.effectiveScreenLines st
            then SoftWrap.ScreenLineOn
            else SoftWrap.ScreenLineOff
      pure (SoftWrap.WrappedRows (SoftWrap.defaultWrapOpts (View.bodyContentWidth paneWidth fv)) screenLines)
    else pure SoftWrap.LineRows

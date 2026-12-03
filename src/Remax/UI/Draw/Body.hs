{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

module Remax.UI.Draw.Body
  ( idleBody
  , renderFile
  ) where

import Brick qualified as Brick
import Brick.Types qualified as BrickTypes
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Text qualified as T
import Graphics.Vty qualified as V
import Remax.Config qualified as Config
import Remax.Conversation qualified as Conv
import Remax.DiffModel qualified as DiffModel
import Remax.Highlight qualified as Highlight
import Remax.LineRange qualified as LineRange
import Remax.Modal qualified as Modal
import Remax.SoftWrap qualified as SoftWrap
import Remax.Store qualified as Store
import Remax.UI.Core.Anchor qualified as Anchor
import Remax.UI.Core.Attrs qualified as Attrs
import Remax.UI.Core.Ink qualified as Ink
import Remax.UI.Core.Markdown qualified as Markdown
import Remax.UI.Core.Threads qualified as Threads
import Remax.UI.Core.Types qualified as Types
import Remax.UI.Core.Verdict qualified as Verdict
import Remax.UI.Core.View qualified as View
import Remax.UI.Core.Widgets qualified as Widgets
import Remax.UI.Core.WordDiff qualified as WordDiff
import Remax.UI.Draw.Notes qualified as DrawNotes
import Remax.Zipper qualified as Z

idleBody :: Types.St -> BrickTypes.Widget Types.Name
idleBody st =
  let
    keys = Config.cfgKeys (Types.stConfig st)
    hint =
      if length (Types.stRoots st) > 1
        then "  watching for changes · gr switches repository · :base"
        else "  watching for changes · :base REF or :mode switches the view"
  in
    -- On its own line, and last, because this is the screen a reader
    -- reaches with nothing to do on it — and the one they reach by
    -- opening remax somewhere there was nothing to review, wanting out
    -- again. It used to sit at the end of the line above, behind three
    -- other things.

    Brick.padBottom Brick.Max . Brick.padRight Brick.Max $
      Brick.vBox
        [ Brick.txt " "
        , Brick.withAttr Attrs.doneMarkAttr (Brick.txt "  ✓ all clear — nothing to review")
        , Brick.txt " "
        , Brick.withAttr Attrs.hintAttr (Brick.txt hint)
        , -- the key lit and the word dim, the way the space menu reads,
          -- rather than in the colour that everywhere else means reviewed
          Brick.hBox
            [ Brick.withAttr Attrs.noteInlineAttr (Brick.txt ("  " <> Types.quitKeys keys))
            , Brick.withAttr Attrs.hintAttr (Brick.txt " quits")
            ]
        ]

data RowItem = RowItem
  { riRow :: DiffModel.RowR
  , riPoint :: Int
  , riGuide :: [Types.GuideLine]
  , riLevel :: Maybe Store.Importance
  , riEmph :: [(Int, Int)]
  , riThreads :: [Threads.ThreadLine]
  , riMark :: Maybe (Char, Brick.AttrName)
  , riIndex :: Int
  }

data Block = Block
  { blAbove :: [V.Image]
  , blLines :: [V.Image]
  , blFocus :: Maybe BlockFocus
  }

data BlockFocus = BlockFocus
  { bfRow :: Int
  , bfCol :: Int
  , bfFirst :: Int
  , bfLast :: Int
  }

data ScreenFocus = ScreenFocus
  { sfRow :: Int
  , sfCol :: Int
  , sfTop :: Int
  , sfBottom :: Int
  }

data WindowView = WindowView
  { wvLo :: Int
  , wvHi :: Int
  , wvCursorOut :: Int
  , wvItems :: [RowItem]
  }

data RowPaint = RowPaint
  { rpPens :: Ink.PenSet
  , rpRowPens :: Ink.PenSet
  , rpBarName :: Brick.AttrName
  , rpBarGlyph :: Char
  , rpNumW :: Int
  , rpHOff :: Int
  , rpIsCursor :: Bool
  , rpVerdict :: Maybe Store.Verdict
  , rpMark :: Maybe (Char, Brick.AttrName)
  }

renderFile :: Int -> Int -> Types.St -> Types.FileView -> BrickTypes.Widget Types.Name
renderFile paneWidth screenRows st fv =
  let
    view = windowView paneWidth screenRows st fv
    numW = View.gutterWidth fv
    curCol = snd (Modal.cursorRC (Types.fvEd fv))
    -- how far the whole window is shifted right; every line shifts in
    -- step, so it is worked out once rather than per row
    hOff = if Types.stSoftWrap st then 0 else View.hScrollFor paneWidth numW curCol
    -- keep a margin of context visible around the cursor, so the view
    -- scrolls before the cursor reaches the top or bottom edge; virtual
    -- note rows above the cursor shift where it lands in the rendering
    cursorIn = wvCursorOut view - wvLo view
    scrollOff = Config.cfgScrolloff (Types.stConfig st)
    inline = do
      np <- Types.stNotePopup st
      case View.popupPlacement st np of
        View.Inline boxRow -> Just (boxRow, np)
        _ -> Nothing
  in
    BrickTypes.Widget BrickTypes.Greedy BrickTypes.Fixed $ do
      ctx <- BrickTypes.getContext
      let
        pens = Ink.PenSet (BrickTypes.ctxAttrName ctx) (BrickTypes.ctxAttrMap ctx)
        blocks = map (rowImages paneWidth st fv pens numW hOff inline) (wvItems view)
        bodyImg = Brick.raw (composeBody st fv screenRows (wvHi view) pens blocks)
        roomy focus = sfBottom focus - sfTop focus + 1 + 2 * scrollOff <= screenRows - bodyChromeRows
        (focusTop, focusBottom, placed) = case screenFocus blocks of
          Just focus ->
            ( if roomy focus then sfTop focus else sfRow focus
            , if roomy focus then sfBottom focus else sfRow focus
            , Brick.showCursor Types.TheCursor (Brick.Location (sfCol focus, sfRow focus)) bodyImg
            )
          Nothing ->
            let
              cursorRender =
                sum (map (\b -> length (blAbove b) + length (blLines b)) (take cursorIn blocks))
                  + maybe 0 (length . blAbove) (Types.safeIdx blocks cursorIn)
            in
              (cursorRender, cursorRender, bodyImg)
        marginTop = max 0 (focusTop - scrollOff)
        marginHeight = focusBottom + scrollOff - marginTop + 1
      BrickTypes.render (Brick.visibleRegion (Brick.Location (0, marginTop)) (1, marginHeight) placed)

bodyChromeRows :: Int
bodyChromeRows = 6

-- Which display row the view keeps in sight, and where the window
-- that carries it starts. lo is the body's origin: nothing above it
-- is drawn, so the pane never asks brick for a row it cannot reach.
windowView :: Int -> Int -> Types.St -> Types.FileView -> WindowView
windowView paneWidth screenRows st fv =
  let
    rows = Types.fvRows fv
    (cursorOut, lo) = View.bodyWindow screenRows st fv
    hi = min (Types.fvRowCount fv) (lo + View.windowSpanFor screenRows)
    -- one walk to the window, shared by everything that reads it
    fromLo = drop lo rows
    windowed = take (hi - lo) fromLo
    beyond = drop (hi - lo) fromLo
    -- the buffer row each removed line now sits before, so a line-wise
    -- selection can honestly include the deletions it would verdict.
    -- The scan only has to cover the window, seeded with the answer for
    -- the row just past it: the first real row that follows, or the end
    -- of the buffer when nothing does.
    seedPoint =
      case Maybe.mapMaybe DiffModel.rNewRow beyond of
        (p : _) -> p
        [] -> View.lastRestingRow fv
    points =
      drop 1 (scanr (\row acc -> Maybe.fromMaybe acc (DiffModel.rNewRow row)) seedPoint windowed)
    guideRows =
      take (hi - lo) (drop lo (View.shownGuideLines (View.noteTextWidth paneWidth fv) st rows))
    -- worked out once for the whole file when the rows were built, so
    -- the marks are the same wherever the window happens to sit
    emphs = take (hi - lo) (drop lo (Types.fvEmph fv))
    convsAt i = Anchor.conversationsAt st fv i
    threadWidth = View.noteTextWidth paneWidth fv
    threadRows = take (hi - lo) (drop lo (map (Threads.rowLines st threadWidth . convsAt) [0 .. Types.fvRowCount fv - 1]))
    marks = take (hi - lo) (drop lo (map (markOf . convsAt) [0 .. Types.fvRowCount fv - 1]))
    levels = take (hi - lo) (drop lo (View.runLevels st rows))
    item rowIx (row, level) point guide emph threads mark =
      RowItem {riRow = row, riPoint = point, riGuide = guide, riLevel = level, riEmph = emph, riThreads = threads, riMark = mark, riIndex = rowIx}
  in
    WindowView
      { wvLo = lo
      , wvHi = hi
      , wvCursorOut = cursorOut
      , wvItems = List.zipWith7 item [lo ..] (zip windowed levels) points guideRows emphs threadRows marks
      }

-- The gutter glyph a conversation gives its line: a GitHub thread
-- outranks a draft of your own.
markOf :: [Conv.Conversation] -> Maybe (Char, Brick.AttrName)
markOf convs =
  let
    kind c = case Conv.convVenue c of
      Conv.ReviewThread (Just _) _ -> Just ('\8618', Attrs.replyInlineAttr)
      Conv.ReviewThread Nothing _ -> Just ('@', Attrs.questionMarkAttr)
      _ -> Nothing
  in
    case Maybe.mapMaybe kind convs of
      [] -> Nothing
      (first : rest) -> Just (Maybe.fromMaybe first (List.find ((== '\8618') . fst) (first : rest)))

-- One row's images: the line itself, then any note rows folded under
-- it, then the note box when it is being written under this line, with
-- where the cursor sits in them if it is here: on the line, or in the
-- box while one is open. Counting the cursor's screen row off the
-- images that precede it is how the cursor stays put whatever the
-- notes above it do.
rowImages :: Int -> Types.St -> Types.FileView -> Ink.PenSet -> Int -> Int -> Maybe (Int, Types.NotePopup) -> RowItem -> Block
rowImages paneWidth st fv pens numW hOff inline item =
  let
    r = riRow item
    ed = Types.fvEd fv
    curH = Types.clampH (Types.fvRuns fv) (Types.stCurH st)
    isCurRun = DiffModel.rRunIx r == Just curH
    isCursor = DiffModel.rNewRow r == Just (fst (Modal.cursorRC ed))
    inSel = rowSelected (Modal.selectionRows ed) r (riPoint item)
    inLineSel = rowSelected (Modal.lineSelectionRows ed) r (riPoint item)
    verdict = Maybe.listToMaybe (Maybe.mapMaybe (`Map.lookup` Types.stVerdicts st) (Verdict.rowFeedbackKeys r))
    settling = Maybe.listToMaybe (Maybe.mapMaybe (`Map.lookup` Types.stSettling st) (Verdict.rowFeedbackKeys r))
    wash = rowWash st fv r verdict settling
    wrapped = fmap (\opts -> (opts, SoftWrap.lineLayout opts (DiffModel.rText r))) (View.bodyWrapOpts st paneWidth fv)
    rowPensFor selected =
      if selected
        then Ink.penUnder Attrs.selAttr pens
        else maybe pens (`Ink.penUnder` pens) wash
    paint =
      RowPaint
        { rpPens = pens
        , -- a selected line reads every attribute it draws against a map
          -- whose default is the selection, so tokens that set only a
          -- foreground pick the highlight up behind them
          rpRowPens = rowPensFor (if Maybe.isJust wrapped then inLineSel else inSel)
        , -- the first gutter column doubles as the border between tray
          -- and body: drawn on every row, in the highlight color across
          -- the current hunk's rows and in its importance color across
          -- any other rated hunk's; the second column carries the
          -- line's status, so neither ever hides the other
          rpBarName = case (isCurRun, riLevel item) of
            (True, _) -> Attrs.curRunAttr
            (False, Just level) -> Attrs.importanceAttr level
            (False, Nothing) -> Attrs.borderAttr
        , rpBarGlyph = if isCurRun then '\9612' else '\9614' -- wide ▌, thin ▎
        , rpNumW = numW
        , rpHOff = hOff
        , rpIsCursor = isCursor
        , rpVerdict = verdict
        , rpMark = riMark item
        }
    selectedPost = case Types.currentBand st of
      Just band -> Just (Types.bandConv band, Types.bandPost band)
      Nothing -> Nothing
    -- reviewed lines keep their full syntax colors; the gutter dot
    -- and the tray checkmark already say "answered for", and dimming
    -- whole regions made the buffer feel murky
    fitWith selected img =
      if selected || Maybe.isJust wash
        then Ink.fitRow (Ink.penPlain (rowPensFor selected)) paneWidth img
        else img
    fitted = fitWith inSel
    lineImgs =
      case wrapped of
        Nothing ->
          [ fitted
              ( Ink.spanInk
                  paneWidth
                  [ barInk paint
                  , statusInk paint r
                  , numInk paint r
                  , markInk paint r
                  , contentInk paint (Modal.charSelection ed) (riEmph item) r
                  ]
              )
          ]
        Just (opts, layout) ->
          let
            segSelected wseg = inLineSel || screenSegSelected ed opts layout r (riPoint item) wseg
            look wseg =
              SegLook
                { slPaint = paint {rpRowPens = rowPensFor (segSelected wseg)}
                , slFit = fitWith (segSelected wseg)
                }
          in
            wrappedLineImgs paneWidth look opts layout (Modal.charSelection ed) (riEmph item) r
    lineRows = lineImgs ++ map (threadInk paneWidth paint selectedPost) (riThreads item)
    above = map (guideInk paneWidth paint) (riGuide item)
  in
    case inline of
      Just (boxRow, np)
        | boxRow == riIndex item ->
            let
              box = DrawNotes.inlineBox st np pens (View.noteTextWidth paneWidth fv)
              first = length lineRows
              lead = numW + 5
            in
              Block
                { blAbove = above
                , blLines = lineRows ++ map (boxInk paneWidth paint) (DrawNotes.ibRows box)
                , blFocus =
                    Just
                      BlockFocus
                        { bfRow = first + DrawNotes.ibCursorRow box
                        , bfCol = lead + DrawNotes.ibCursorCol box
                        , bfFirst = first
                        , bfLast = first + length (DrawNotes.ibRows box) - 1
                        }
                }
      Just _ -> Block {blAbove = above, blLines = lineRows, blFocus = Nothing}
      Nothing ->
        Block
          { blAbove = above
          , blLines = lineRows
          , blFocus = if isCursor then Just (lineFocus numW hOff ed (fmap snd wrapped)) else Nothing
          }

lineFocus :: Int -> Int -> Modal.EdState -> Maybe SoftWrap.LineLayout -> BlockFocus
lineFocus numW hOff ed wrapped =
  let
    col = snd (Modal.cursorRC ed)
  in
    case wrapped of
      Nothing -> BlockFocus {bfRow = 0, bfCol = numW + 5 + col - hOff, bfFirst = 0, bfLast = 0}
      Just layout ->
        let
          (subRow, subCol) = SoftWrap.cursorScreenPos layout col
        in
          BlockFocus {bfRow = subRow, bfCol = numW + 5 + subCol, bfFirst = subRow, bfLast = subRow}

data SegLook = SegLook
  { slPaint :: RowPaint
  , slFit :: V.Image -> V.Image
  }

wrappedLineImgs ::
  Int ->
  (SoftWrap.WrapSeg -> SegLook) ->
  SoftWrap.WrapOpts ->
  SoftWrap.LineLayout ->
  Maybe ((Int, Int), (Int, Int)) ->
  [(Int, Int)] ->
  DiffModel.RowR ->
  [V.Image]
wrappedLineImgs paneWidth look opts layout charSel emph r =
  let
    paintSeg (wseg, toks) =
      let
        SegLook {slPaint = paint, slFit = fit} = look wseg
      in
        fit $
          Ink.spanInk
            paneWidth
            ( gutterPieces paint r wseg
                ++ [wrappedContentInk paint opts charSel emph r wseg toks]
            )
  in
    map paintSeg (Ink.sliceSegs (SoftWrap.wrapSegments layout) (wrappedTokens r))

wrappedTokens :: DiffModel.RowR -> [Highlight.Seg]
wrappedTokens r =
  if DiffModel.rMark r == '-'
    then case Widgets.nonEmptySegs (DiffModel.rToks r) of
      [] -> [(Attrs.removedTextAttr, DiffModel.rText r)]
      _ -> DiffModel.rToks r
    else Verdict.effRuns r

gutterPieces :: RowPaint -> DiffModel.RowR -> SoftWrap.WrapSeg -> [Int -> V.Image]
gutterPieces paint r wseg =
  if SoftWrap.wsScreenRow wseg == 0
    then [barInk paint, statusInk paint r, numInk paint r, markInk paint r]
    else [barInk paint, contGutterInk paint, hangInk paint (SoftWrap.wsLeadCols wseg)]

contGutterInk :: RowPaint -> Int -> V.Image
contGutterInk paint left =
  Ink.inkT left (Ink.penPlain (rpRowPens paint)) (T.replicate (rpNumW paint + 4) " ")

hangInk :: RowPaint -> Int -> Int -> V.Image
hangInk paint lead left =
  Ink.inkT left (Ink.penPlain (rpRowPens paint)) (T.replicate lead " ")

clipSelection :: SoftWrap.WrapSeg -> (Int, Maybe Int) -> Maybe (Int, Maybe Int)
clipSelection wseg (cs, mEnd) =
  let
    start = SoftWrap.wsStart wseg
    end = SoftWrap.wsEnd wseg
    reachesSegment = if SoftWrap.wsIsLast wseg then cs <= end else cs < end
    endsBefore = maybe False (< start) mEnd
  in
    if reachesSegment && not endsBefore
      then Just (max start cs - start, fmap (\e -> min (end - 1) e - start) mEnd)
      else Nothing

wrappedContentInk ::
  RowPaint ->
  SoftWrap.WrapOpts ->
  Maybe ((Int, Int), (Int, Int)) ->
  [(Int, Int)] ->
  DiffModel.RowR ->
  SoftWrap.WrapSeg ->
  [Highlight.Seg] ->
  Int ->
  V.Image
wrappedContentInk paint opts charSel emph r wseg toks left =
  let
    rowPens = rpRowPens paint
    tabstop = SoftWrap.woTabstop opts
    vcol = SoftWrap.wsStartVcol wseg
    marks = WordDiff.clipSpans (SoftWrap.wsStart wseg) (SoftWrap.wsEnd wseg) emph
    wash = if DiffModel.rMark r == '-' then Attrs.removedWordAttr else Attrs.addedWordAttr
  in
    case rowSpan charSel r >>= clipSelection wseg of
      Just (s, mEnd) -> Ink.selInkTabs tabstop vcol rowPens left toks s mEnd
      Nothing
        | not (null marks) -> Ink.emphInkTabs tabstop vcol wash rowPens left marks toks
        | otherwise ->
            case Widgets.nonEmptySegs toks of
              [] ->
                if SoftWrap.wsScreenRow wseg == 0
                  then Ink.inkT left (Ink.penPlain rowPens) " "
                  else V.emptyImage
              filled -> Ink.segsInkTabs tabstop vcol rowPens left filled

boxInk :: Int -> RowPaint -> V.Image -> V.Image
boxInk paneWidth paint box =
  Ink.spanInk
    paneWidth
    [ \left -> Ink.inkT left (Ink.penFor (rpPens paint) (rpBarName paint)) (T.singleton (rpBarGlyph paint))
    , \left -> Ink.inkT left (Ink.penPlain (rpPens paint)) (T.replicate (rpNumW paint + 4) " ")
    , const box
    ]

rowWash :: Types.St -> Types.FileView -> DiffModel.RowR -> Maybe Store.Verdict -> Maybe Int -> Maybe Brick.AttrName
rowWash st fv r verdict settling =
  let
    lit sp line =
      Types.spRoot sp == Types.stRoot st
        && Types.spPath sp == Types.fvPath fv
        && LineRange.linesContain (Types.spLines sp) line
  in
    case (Types.stSpotlight st, DiffModel.rNewRow r) of
      (Just sp, Just row) | lit sp (row + 1) -> Just Attrs.spotlightWashAttr
      _ -> verdictWash r verdict settling

verdictWash :: DiffModel.RowR -> Maybe Store.Verdict -> Maybe Int -> Maybe Brick.AttrName
verdictWash r verdict settling =
  if DiffModel.rMark r == ' '
    then Nothing
    else case verdict of
      Nothing -> Just (if DiffModel.rMark r == '-' then Attrs.removedWashAttr else Attrs.addedWashAttr)
      Just Store.Flagged -> Just Attrs.flaggedWashAttr
      Just Store.Questioned -> Just Attrs.questionedWashAttr
      Just Store.Reviewed -> fmap Attrs.settleAttr settling

screenSegSelected ::
  Modal.EdState ->
  SoftWrap.WrapOpts ->
  SoftWrap.LineLayout ->
  DiffModel.RowR ->
  Int ->
  SoftWrap.WrapSeg ->
  Bool
screenSegSelected ed opts layout r point wseg =
  case Modal.screenLineSelection ed of
    Nothing -> False
    Just ((lr, lc), (hr, hc)) ->
      let
        subRowIn rowLayout col = SoftWrap.wsScreenRow (SoftWrap.screenLineOf rowLayout col)
        sub = SoftWrap.wsScreenRow wseg
        loSubRow = subRowIn (SoftWrap.lineLayout opts (rowTextAt ed lr)) lc
      in
        case DiffModel.rNewRow r of
          Just nr ->
            nr >= lr
              && nr <= hr
              && (nr > lr || sub >= subRowIn layout lc)
              && (nr < hr || sub <= subRowIn layout hc)
          Nothing -> (point > lr && point <= hr) || (point == lr && loSubRow == 0)

rowTextAt :: Modal.EdState -> Int -> T.Text
rowTextAt ed row =
  let
    z = Modal.edZipper ed
    here = fst (Modal.cursorRC ed)
  in
    case compare row here of
      EQ -> Z.currentLine z
      LT -> Maybe.fromMaybe T.empty (Types.safeIdx (Z.linesAbove z) (here - row - 1))
      GT -> Maybe.fromMaybe T.empty (Types.safeIdx (Z.linesBelow z) (row - here - 1))

rowSelected :: Maybe (Int, Int) -> DiffModel.RowR -> Int -> Bool
rowSelected lineSel r point =
  case lineSel of
    Nothing -> False
    Just (a, b) -> case DiffModel.rNewRow r of
      Just nr -> nr >= a && nr <= b
      -- a removed line counts when its resting point does,
      -- matching how verdicts scope it
      Nothing -> point >= a && point <= b

-- the column span of the char selection on one display row: start
-- col, and Nothing for "through end of line"
rowSpan :: Maybe ((Int, Int), (Int, Int)) -> DiffModel.RowR -> Maybe (Int, Maybe Int)
rowSpan charSel r = do
  ((lr, lc), (hr, hc)) <- charSel
  nr <- DiffModel.rNewRow r
  if nr < lr || nr > hr
    then Nothing
    else
      Just
        ( if nr == lr then lc else 0
        , if nr == hr then Just hc else Nothing
        )

barInk :: RowPaint -> Int -> V.Image
barInk paint left =
  Ink.inkT left (Ink.penFor (rpRowPens paint) (rpBarName paint)) (T.singleton (rpBarGlyph paint))

-- the cursor paints this cell yellow and renders the verdict
-- glyph in black over it — shape carries the meaning where the
-- colors would fight the background (• pending, ✓ reviewed,
-- ! flagged, ? questioned)
statusInk :: RowPaint -> DiffModel.RowR -> Int -> V.Image
statusInk paint r left =
  let
    rowPens = rpRowPens paint
    statusPick = case rpVerdict paint of
      Just Store.Flagged -> Just ('!', Attrs.flagMarkAttr)
      Just Store.Questioned -> Just ('?', Attrs.questionMarkAttr)
      Just Store.Reviewed -> Just ('\10003', Attrs.doneMarkAttr)
      Nothing ->
        case (rpMark paint, DiffModel.rKey r) of
          (Just mark, _) -> Just mark
          (Nothing, Just _) -> Just ('\8226', Attrs.pendingMarkAttr)
          (Nothing, Nothing) -> Nothing
  in
    case (rpIsCursor paint, statusPick) of
      (True, Just (c, a)) ->
        Ink.inkT left (Ink.penFor (Ink.penUnder Attrs.cursorMarkAttr rowPens) a) (T.singleton c)
      (True, Nothing) -> Ink.inkT left (Ink.penFor rowPens Attrs.cursorMarkAttr) " "
      (False, Just (c, a)) -> Ink.inkT left (Ink.penFor rowPens a) (T.singleton c)
      (False, Nothing) -> Ink.inkT left (Ink.penPlain rowPens) " "

numInk :: RowPaint -> DiffModel.RowR -> Int -> V.Image
numInk paint r left =
  let
    rowPens = rpRowPens paint
    numW = rpNumW paint
    numAttr
      | rpIsCursor paint = Attrs.lineNrCurAttr
      | rpVerdict paint == Just Store.Reviewed = Attrs.lineNrDoneAttr
      | otherwise = Attrs.lineNrAttr
  in
    case DiffModel.rNewRow r of
      Just nr ->
        Ink.inkT left (Ink.penFor rowPens numAttr) (T.justifyRight numW ' ' (Types.tshow (nr + 1)) <> " ")
      Nothing ->
        Ink.inkT left (Ink.penFor rowPens Attrs.lineNrAttr) (T.replicate (numW + 1) " ")

markInk :: RowPaint -> DiffModel.RowR -> Int -> V.Image
markInk paint r left =
  let
    glyph = if DiffModel.rMark r == '-' then '\8722' else DiffModel.rMark r
  in
    Ink.inkT left (Ink.penFor (rpRowPens paint) (Ink.markerAttrFor (DiffModel.rMark r))) (T.pack [glyph, ' '])

-- content shifted hOff columns left, for reading long lines:
-- the view follows the cursor horizontally while the gutter
-- stays pinned
contentInk :: RowPaint -> Maybe ((Int, Int), (Int, Int)) -> [(Int, Int)] -> DiffModel.RowR -> Int -> V.Image
contentInk paint charSel emph r left =
  let
    hOff = rpHOff paint
    rowPens = rpRowPens paint
    marks = WordDiff.shiftSpans hOff emph
    sliced = snd (Ink.splitAtCol hOff (Verdict.effRuns r))
  in
    if DiffModel.rMark r == '-'
      then removedInk rowPens marks (removedSegs hOff r) left
      else case rowSpan charSel r of
        -- a live selection outranks the marks: it is what the
        -- reader is pointing at this instant
        Just (s, mEnd)
          | Maybe.fromMaybe maxBound mEnd >= hOff ->
              Ink.selInk rowPens left sliced (max 0 (s - hOff)) (fmap (subtract hOff) mEnd)
        _
          | not (null marks) -> Ink.emphInk Attrs.addedWordAttr rowPens left marks sliced
        _ ->
          case Widgets.nonEmptySegs sliced of
            [] -> Ink.inkT left (Ink.penPlain rowPens) " "
            filled -> Ink.segsInk rowPens left filled

removedSegs :: Int -> DiffModel.RowR -> [Highlight.Seg]
removedSegs hOff r =
  case Widgets.nonEmptySegs (snd (Ink.splitAtCol hOff (DiffModel.rToks r))) of
    [] -> [(Attrs.removedTextAttr, Widgets.padT (T.drop hOff (DiffModel.rText r)))]
    filled -> filled

removedInk :: Ink.PenSet -> [(Int, Int)] -> [Highlight.Seg] -> Int -> V.Image
removedInk rowPens marks shown left =
  if null marks
    then Ink.segsInk rowPens left shown
    else Ink.emphInk Attrs.removedWordAttr rowPens left marks shown

-- the reviewer's note renders inline as virtual rows under
-- the line it annotates — visible where the feedback lives
guideInk :: Int -> RowPaint -> Types.GuideLine -> V.Image
guideInk paneWidth paint guide =
  case guide of
    Types.GuideTour nl -> tourGuideInk paneWidth paint nl
    Types.GuideImportance level -> importanceInk paneWidth paint level

importanceInk :: Int -> RowPaint -> Store.Importance -> V.Image
importanceInk paneWidth paint level =
  let
    attr = Ink.penFor (rpPens paint) (Attrs.importanceAttr level)
    body = T.replicate (rpNumW paint + 4) " " <> "\8595 " <> Store.importanceText level <> " \8595"
  in
    Ink.spanInk
      paneWidth
      [ \left -> Ink.inkT left (Ink.penFor (rpPens paint) (rpBarName paint)) (T.singleton (rpBarGlyph paint))
      , \left -> Ink.inkT left attr body
      ]

tourGuideInk :: Int -> RowPaint -> Types.NoteLine -> V.Image
tourGuideInk paneWidth paint nl =
  let
    attr = Ink.penFor (rpPens paint) Attrs.guideAttr
    lead = if Types.nlOpens nl then "\9656 " else "  "
    body = T.replicate (rpNumW paint + 4) " " <> lead <> Types.nlText nl
  in
    Ink.spanInk
      paneWidth
      [ \left -> Ink.inkT left (Ink.penFor (rpPens paint) (rpBarName paint)) (T.singleton (rpBarGlyph paint))
      , \left -> Ink.fitRow attr left (Ink.inkT left attr body)
      ]

-- A conversation's row under its line: the author column, the rail
-- and the body, washed when the band is on its post.
threadInk :: Int -> RowPaint -> Maybe (Conv.ConversationId, Int) -> Threads.ThreadLine -> V.Image
threadInk paneWidth paint selected tl =
  let
    banded = case (selected, Threads.tlPost tl) of
      (Just (cid, i), Just j) -> cid == Threads.tlConv tl && i == j
      _ -> False
    pens = if banded then Ink.penUnder Attrs.selAttr (rpPens paint) else rpPens paint
    penOf seg =
      let
        base = Ink.penFor pens (Markdown.segAttr seg)
      in
        maybe base (V.withURL base) (Markdown.segUrl seg)
    indent = T.replicate (rpNumW paint + 4) " "
    pieces =
      (\left -> Ink.inkT left (Ink.penFor pens (rpBarName paint)) (T.singleton (rpBarGlyph paint)))
        : (\left -> Ink.inkT left (Ink.penPlain pens) indent)
        : map (\seg left -> Ink.inkT left (penOf seg) (Markdown.segText seg)) (Threads.tlSegs tl)
    drawn = Ink.spanInk paneWidth pieces
  in
    if banded
      then Ink.fitRow (Ink.penPlain pens) paneWidth drawn
      else drawn

-- the cursor's screen row, or nothing at all when the window
-- carries no row for the cursor's line — an all-removed file
-- owns no buffer rows, and nothing there can wear a cursor
screenFocus :: [Block] -> Maybe ScreenFocus
screenFocus blocks =
  let
    findY _ [] = Nothing
    findY y (block : rest) =
      let
        start = y + length (blAbove block)
      in
        case blFocus block of
          Just focus ->
            Just
              ScreenFocus
                { sfRow = start + bfRow focus
                , sfCol = bfCol focus
                , sfTop = start + bfFirst focus
                , sfBottom = start + bfLast focus
                }
          Nothing -> findY (start + length (blLines block)) rest
  in
    findY (0 :: Int) blocks

composeBody :: Types.St -> Types.FileView -> Int -> Int -> Ink.PenSet -> [Block] -> V.Image
composeBody st fv screenRows hi pens blocks =
  let
    -- always leave border tail below the window so the divider
    -- spans the pane even when the content is shorter than the
    -- screen. Rows past the window are never addressed, so the
    -- tail only has to outlast the pane, not the file.
    tailRows =
      max
        (min (Types.fvRowCount fv - hi) (View.windowRowsFor screenRows))
        (max 60 screenRows)
    bodyRows =
      concatMap (\block -> blAbove block ++ blLines block) blocks
        ++ [V.charFill (Types.stBorder st) '\9614' (1 :: Int) tailRows]
    -- every row filled out to the width of the widest, so no
    -- attribute runs on past the text it belongs to
    fullWidth = maximum (0 : map V.imageWidth bodyRows)
    squared img =
      let
        short = fullWidth - V.imageWidth img
      in
        if short <= 0
          then img
          else V.horizJoin img (V.charFill (Ink.penPlain pens) ' ' short (V.imageHeight img))
  in
    V.vertCat (map squared bodyRows)

{-# LANGUAGE OverloadedStrings #-}

-- A helix-flavored modal layer over text-zipper, selection-first: word
-- motions select the span they cross (so `wc` is "change word"), `v`
-- makes every motion extend, `x` selects lines, and d/c act on whatever
-- is selected. Insert is entered by i/a/I/A/o/O/c; undo is a bounded
-- stack of zipper snapshots, one per insert session or structural edit.
--
-- It is also the shared editing engine underneath the other keymap
-- families: `handleNormal` is helix's own grammar, but the verbs below it
-- (deleteSel, changeSel, yankSel, indentLines, …) all act on whatever
-- edSelAnchor/edSelKind say, so Remax.Vi drives the same verbs by
-- building the selection operator-first and Remax.Emacs by building it
-- from the mark.
module Remax.Modal
  ( Mode (..)
  , SelKind (..)
  , WantCol (..)
  , CursorBound (..)
  , ScreenLineRegion (..)
  , EdState (..)
  , InsertEntry (..)
  , InsertResult (..)
  , newEdState
  , bufferLines
  , bufferLineCount
  , bufferUpward
  , cursorRC
  , lineAt
  , WordClass (..)
  , CharClass (..)
  , charClass
  , matchEnclosing
  , matchingBracket
  , nextPos
  , prevPos
  , plainMove
  , greedyWrap
  , selectionRows
  , lineSelectionRows
  , screenLineSelection
  , screenLineRegion
  , screenLineActive
  , wrapOptsOf
  , screenLineStep
  , bufferLineStep
  , screenLineStart
  , screenLineFirstNonBlank
  , screenLineLastCol
  , screenLineEndInsert
  , screenLineMid
  , screenLineBounds
  , insertStartPlace
  , insertEndPlace
  , deleteHalfOpen
  , charSelection
  , collapse
  , selectLine
  , hasPending
  , pendingLabel
  , matchMenu
  , handleNormal
  , handleInsert
  , deleteSel
  , changeSel
  , yankSel
  , yankInto
  , pasteSel
  , indentLines
  , joinLines
  , toggleCase
  , mapSelChars
  , replaceSel
  , openLine
  , enterInsert
  , deleteCharRange
  , replaceRows
  , undo
  , redo
  ) where

import Data.Char qualified as Char
import Data.List qualified as List
import Data.List.NonEmpty qualified as NEL
import Data.Maybe qualified as Maybe
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Graphics.Vty qualified as V
import Remax.SoftWrap qualified as SoftWrap
import Remax.Zipper qualified as Z

data Mode = Normal | Insert
  deriving (Eq, Show)

data SelKind = CharSel | LineSel | ScreenLineSel
  deriving (Eq, Show)

data WantCol = WantCol !Int | WantEnd
  deriving (Eq, Show)

data CursorBound = BoundOpen | BoundViNormal
  deriving (Eq, Show)

data ScreenLineRegion
  = ScreenLineFull !Int !Int
  | ScreenLinePartial !(Int, Int) !(Int, Int)
  deriving (Eq, Show)

-- A prefix key waiting for its second half: g-goto, or a find/till
-- waiting for its target character.
data Pending
  = NoPending
  | PendingG
  | PendingFind FindKind
  | PendingReplace
  | -- helix's match menu: m, then what to do with the pair
    PendingMatch
  | PendingSurround SurroundAct
  | -- mr has taken the pair to look for and wants the one to put back
    PendingSurroundTo Char
  | PendingObject ObjSide
  deriving (Eq, Show)

-- What the m menu is about to do to a surrounding pair.
data SurroundAct = SurroundAdd | SurroundDelete | SurroundReplace
  deriving (Eq, Show)

-- Whether a text object takes the delimiters with it.
data ObjSide = ObjInside | ObjAround
  deriving (Eq, Show)

data FindKind = FindFwd | FindBack | TillFwd | TillBack
  deriving (Eq, Show)

-- How the last insert session was entered, so '.' can re-enter the same
-- way before replaying the recorded keys.
data InsertEntry
  = EntryI
  | EntryAppend
  | EntryBOL
  | EntryEOL
  | EntryBelow
  | EntryAbove
  | EntryChange
  deriving (Eq, Show)

data EdState = EdState
  { edZipper :: Z.TextZipper T.Text
  , edMode :: Mode
  , edSelAnchor :: Maybe (Int, Int) -- selection anchor; head is the cursor
  , edSelKind :: SelKind
  , edExtend :: Bool -- v: motions extend instead of replacing
  , edPending :: Pending
  , edKill :: T.Text -- the kill slot (emacs C-k/C-w/M-w; future helix yank)
  , edCopied :: Bool -- the slot was just filled by a deliberate copy
  , edUndo :: [Z.TextZipper T.Text]
  , edRedo :: [Z.TextZipper T.Text] -- what undo stepped back over; edits clear it
  , edTouched :: Bool -- something was actually changed at least once
  , edInsertEntry :: Maybe InsertEntry -- how the open insert session began
  , edRecording :: [V.Event] -- keys of the open insert session, reversed
  , edLastInsert :: Maybe (InsertEntry, [V.Event]) -- what '.' replays
  , edRowLayout :: SoftWrap.RowLayout
  , edWantCol :: Maybe WantCol
  }

hasPending :: EdState -> Bool
hasPending st = edPending st /= NoPending

pendingLabel :: EdState -> Maybe T.Text
pendingLabel st = case edPending st of
  NoPending -> Nothing
  PendingG -> Just "g"
  PendingMatch -> Just "m"
  PendingSurround SurroundAdd -> Just "ms"
  PendingSurround SurroundDelete -> Just "md"
  PendingSurround SurroundReplace -> Just "mr"
  PendingSurroundTo _ -> Just "mr"
  PendingObject ObjInside -> Just "mi"
  PendingObject ObjAround -> Just "ma"
  PendingFind FindFwd -> Just "f"
  PendingFind FindBack -> Just "F"
  PendingFind TillFwd -> Just "t"
  PendingFind TillBack -> Just "T"
  PendingReplace -> Just "r"

newEdState :: Int -> [T.Text] -> EdState
newEdState row ls =
  EdState
    { edZipper =
        Z.moveCursor (max 0 (min row (length ls - 1)), 0) $
          Z.textZipper (if null ls then [""] else ls) Nothing
    , edMode = Normal
    , edSelAnchor = Nothing
    , edSelKind = CharSel
    , edExtend = False
    , edPending = NoPending
    , edKill = T.empty
    , edCopied = False
    , edUndo = []
    , edRedo = []
    , edTouched = False
    , edInsertEntry = Nothing
    , edRecording = []
    , edLastInsert = Nothing
    , edRowLayout = SoftWrap.LineRows
    , edWantCol = Nothing
    }

bufferLines :: EdState -> [T.Text]
bufferLines = Z.getText . edZipper

-- length (bufferLines st), without rebuilding the list to count it.
bufferLineCount :: EdState -> Int
bufferLineCount = Z.lineCount . edZipper

-- The cursor's line and everything above it, nearest first: what a
-- search upward from the cursor wants, without building the buffer.
bufferUpward :: EdState -> [T.Text]
bufferUpward = Z.linesUpward . edZipper

cursorRC :: EdState -> (Int, Int)
cursorRC = Z.cursorPosition . edZipper

-- The rows covered by a line-wise selection.
selectionRows :: EdState -> Maybe (Int, Int)
selectionRows st =
  case (edSelKind st, edSelAnchor st) of
    (LineSel, Just (ar, _)) -> Just (orderedRows ar (fst (cursorRC st)))
    (ScreenLineSel, Just (ar, _)) -> Just (orderedRows ar (fst (cursorRC st)))
    _ -> Nothing

orderedRows :: Int -> Int -> (Int, Int)
orderedRows a b = (min a b, max a b)

lineSelectionRows :: EdState -> Maybe (Int, Int)
lineSelectionRows st =
  case (edSelKind st, edSelAnchor st) of
    (LineSel, Just (ar, _)) -> Just (orderedRows ar (fst (cursorRC st)))
    _ -> Nothing

screenLineSelection :: EdState -> Maybe ((Int, Int), (Int, Int))
screenLineSelection st =
  case (edSelKind st, edSelAnchor st) of
    (ScreenLineSel, Just a) ->
      let
        c = cursorRC st
      in
        Just (min a c, max a c)
    _ -> Nothing

screenLineRegion :: SoftWrap.WrapOpts -> EdState -> (Int, Int) -> (Int, Int) -> ScreenLineRegion
screenLineRegion opts st a b =
  let
    loPos = min a b
    hiPos = max a b
    ls = bufferLines st
    loLine = lineAt ls (fst loPos)
    hiLine = lineAt ls (fst hiPos)
    start = (fst loPos, SoftWrap.wsStart (SoftWrap.screenLineOf (SoftWrap.lineLayout opts loLine) (snd loPos)))
    end = (fst hiPos, SoftWrap.wsEnd (SoftWrap.screenLineOf (SoftWrap.lineLayout opts hiLine) (snd hiPos)))
  in
    if snd start == 0 && snd end == T.length hiLine
      then ScreenLineFull (fst loPos) (fst hiPos)
      else ScreenLinePartial start end

screenLineActive :: EdState -> Maybe SoftWrap.WrapOpts
screenLineActive st =
  case edRowLayout st of
    SoftWrap.WrappedRows opts SoftWrap.ScreenLineOn -> Just opts
    _ -> Nothing

wrapOptsOf :: EdState -> Maybe SoftWrap.WrapOpts
wrapOptsOf st =
  case edRowLayout st of
    SoftWrap.WrappedRows opts _ -> Just opts
    SoftWrap.LineRows -> Nothing

screenSelectionRegion :: EdState -> Maybe ScreenLineRegion
screenSelectionRegion st = do
  (lo, hi) <- screenLineSelection st
  pure $ case wrapOptsOf st of
    Just opts -> screenLineRegion opts st lo hi
    Nothing -> ScreenLineFull (fst lo) (fst hi)

linewiseRegion :: EdState -> Maybe ScreenLineRegion
linewiseRegion st =
  case lineSelectionRows st of
    Just (lo, hi) -> Just (ScreenLineFull lo hi)
    Nothing -> screenSelectionRegion st

-- An inclusive character span, ordered. A char-wise selection always
-- covers at least the cursor's own cell, the way helix draws it.
charSelection :: EdState -> Maybe ((Int, Int), (Int, Int))
charSelection st =
  case (edSelKind st, edSelAnchor st) of
    (CharSel, Just a) ->
      let
        c = cursorRC st
      in
        Just (min a c, max a c)
    _ -> Nothing

undoDepth :: Int
undoDepth = 100

snapshot :: EdState -> [Z.TextZipper T.Text]
snapshot st = take undoDepth (edZipper st : edUndo st)

withUndo :: (Z.TextZipper T.Text -> Z.TextZipper T.Text) -> EdState -> EdState
withUndo f st =
  st
    { edZipper = f (edZipper st)
    , edUndo = snapshot st
    , edRedo = []
    , edTouched = True
    }

-- Nothing means the key is not an editing key and the caller may use it
-- for review-level commands.
handleNormal :: V.Event -> EdState -> Maybe EdState
handleNormal ev st =
  case edPending st of
    PendingG -> Just (handleG ev st {edPending = NoPending})
    PendingFind kind -> Just (handleFind kind ev st {edPending = NoPending})
    PendingReplace -> Just (handleReplace ev st {edPending = NoPending})
    PendingMatch -> Just (handleMatch ev st {edPending = NoPending})
    PendingSurround act ->
      Just (handleSurround act ev st {edPending = NoPending})
    PendingSurroundTo from ->
      Just (handleSurroundTo from ev st {edPending = NoPending})
    PendingObject side ->
      Just (handleObject side ev st {edPending = NoPending})
    NoPending -> handlePlain ev st

handlePlain :: V.Event -> EdState -> Maybe EdState
handlePlain ev st =
  let
    move f = Just (plainMove f st)
  in
    case ev of
      V.EvKey (V.KChar 'r') [] -> Just st {edPending = PendingReplace}
      V.EvKey (V.KChar 'g') [] -> Just st {edPending = PendingG}
      V.EvKey (V.KChar 'm') [] -> Just st {edPending = PendingMatch}
      V.EvKey (V.KChar 'f') [] -> Just st {edPending = PendingFind FindFwd}
      V.EvKey (V.KChar 'F') [] -> Just st {edPending = PendingFind FindBack}
      V.EvKey (V.KChar 't') [] -> Just st {edPending = PendingFind TillFwd}
      V.EvKey (V.KChar 'T') [] -> Just st {edPending = PendingFind TillBack}
      V.EvKey V.KHome [] -> Just (lineStartMove st)
      V.EvKey V.KEnd [] -> Just (lineEndMove st)
      V.EvKey (V.KChar 'h') [] -> move Z.moveLeft
      V.EvKey V.KLeft [] -> move Z.moveLeft
      V.EvKey (V.KChar 'l') [] -> move Z.moveRight
      V.EvKey V.KRight [] -> move Z.moveRight
      V.EvKey (V.KChar 'j') [] -> Just (verticalMove (defaultVertical st) 1 st)
      V.EvKey V.KDown [] -> Just (verticalMove (defaultVertical st) 1 st)
      V.EvKey (V.KChar 'k') [] -> Just (verticalMove (defaultVertical st) (-1) st)
      V.EvKey V.KUp [] -> Just (verticalMove (defaultVertical st) (-1) st)
      V.EvKey (V.KChar 'w') [] -> Just (selectMove wordForwardSel st)
      V.EvKey (V.KChar 'e') [] -> Just (selectMove wordEndSel st)
      V.EvKey (V.KChar 'b') [] -> Just (selectMove wordBackSel st)
      V.EvKey (V.KChar 'x') [] -> Just (selectLine st)
      V.EvKey (V.KChar '%') [] -> Just (selectWholeFile st)
      V.EvKey (V.KChar 'v') [] -> Just (toggleExtend st)
      V.EvKey (V.KChar ';') [] -> Just (collapse st)
      V.EvKey (V.KChar 'd') [] -> Just (deleteSel st)
      V.EvKey (V.KChar 'c') [] -> Just (changeSel st)
      V.EvKey (V.KChar 'i') [] -> Just (enterInsert EntryI id st)
      V.EvKey (V.KChar 'a') [] -> Just (enterInsert EntryAppend Z.moveRight st)
      V.EvKey (V.KChar 'I') [] -> Just (enterInsert EntryBOL (insertStartPlace st) st)
      V.EvKey (V.KChar 'A') [] -> Just (enterInsert EntryEOL (insertEndPlace st) st)
      V.EvKey (V.KChar 'o') [] -> Just (openLine 1 st)
      V.EvKey (V.KChar 'O') [] -> Just (openLine 0 st)
      V.EvKey (V.KChar '~') [] -> Just (toggleCase st)
      V.EvKey (V.KChar '>') [] -> Just (indentLines 1 st)
      V.EvKey (V.KChar '<') [] -> Just (indentLines (-1) st)
      V.EvKey (V.KChar 'J') [] -> Just (joinLines st)
      V.EvKey (V.KChar 'Q') [] -> Just (reflow st)
      V.EvKey (V.KChar 'y') [] -> Just (yankSel st)
      V.EvKey (V.KChar 'p') [] -> Just (pasteSel 1 st)
      V.EvKey (V.KChar 'P') [] -> Just (pasteSel 0 st)
      V.EvKey (V.KChar '.') [] -> Just (repeatInsert st)
      V.EvKey (V.KChar 'u') [] -> Just (undo st)
      V.EvKey (V.KChar 'U') [] -> Just (redo st)
      V.EvKey V.KEsc [] -> Just (collapse st)
      _ -> Nothing

-- y: the selection (or the cursor cell) into the kill slot. Line-wise
-- yanks keep a trailing newline, which is what makes p paste them as
-- whole lines. A deliberate copy, so it is also what reaches the system
-- clipboard.
yankSel :: EdState -> EdState
yankSel st = (yankInto st) {edCopied = True}

-- The same, without claiming a copy was meant. vi's d and c take a copy
-- of what they remove so that p can put it back, but pulling a line out
-- of a file is not "I want this on the system clipboard" — it must not
-- clobber whatever you copied from somewhere else.
yankInto :: EdState -> EdState
yankInto st =
  let
    ls = bufferLines st
    rowText i = case drop i ls of
      (l : _) -> l
      [] -> T.empty
  in
    case linewiseRegion st of
      Just (ScreenLineFull lo hi) ->
        st {edKill = T.unlines (map rowText [lo .. hi])}
      Just (ScreenLinePartial from to) ->
        st {edKill = halfOpenText ls from to <> "\n"}
      Nothing ->
        case charSelection st of
          Just ((lr, lc), (hr, hc)) ->
            let
              extracted =
                if lr == hr
                  then T.take (hc + 1 - lc) (T.drop lc (rowText lr))
                  else
                    T.intercalate
                      "\n"
                      ( T.drop lc (rowText lr)
                          : map rowText [lr + 1 .. hr - 1]
                          ++ [T.take (hc + 1) (rowText hr)]
                      )
            in
              st {edKill = extracted}
          Nothing ->
            let
              (r, c) = cursorRC st
            in
              st {edKill = T.take 1 (T.drop c (rowText r))}

-- p / P: paste the kill slot after / before. A line-wise kill (trailing
-- newline) pastes as whole lines below / above the cursor's line and
-- selects them; a char-wise kill goes after / at the cursor cell and is
-- selected, helix-style.
pasteSel :: Int -> EdState -> EdState
pasteSel offset st =
  let
    k = edKill st
  in
    if T.null k
      then st
      else
        if "\n" `T.isSuffixOf` k
          then
            let
              ls = bufferLines st
              (row, _) = cursorRC st
              at = row + offset
              newRows = T.lines k
              ls2 = take at ls ++ newRows ++ drop at ls
            in
              st
                { edZipper =
                    Z.moveCursor
                      (at + length newRows - 1, 0)
                      (Z.textZipper ls2 Nothing)
                , edUndo = snapshot st
                , edRedo = []
                , edTouched = True
                , edSelAnchor = Just (at, 0)
                , edSelKind = LineSel
                , edExtend = False
                , edWantCol = Nothing
                }
          else
            let
              z0 =
                if offset == 1
                  then Z.moveRight (edZipper st)
                  else edZipper st
              start = Z.cursorPosition z0
              z1 = Z.moveLeft (Z.insertMany k z0)
            in
              st
                { edZipper = z1
                , edUndo = snapshot st
                , edRedo = []
                , edTouched = True
                , edSelAnchor = Just start
                , edSelKind = CharSel
                , edExtend = False
                , edWantCol = Nothing
                }

-- The g-goto menu: line start/end, first non-blank, file start/end.
-- Anything else cancels.
handleG :: V.Event -> EdState -> EdState
handleG ev st =
  let
    lastLineEnd z =
      Z.gotoEOL (Z.moveCursor (max 0 (Z.lineCount z - 1), 0) z)
  in
    case ev of
      V.EvKey (V.KChar 'h') [] -> lineStartMove st
      V.EvKey (V.KChar 'l') [] -> lineEndMove st
      V.EvKey (V.KChar 's') [] -> plainMove (firstNonBlankPlace st) st
      V.EvKey (V.KChar 'j') [] -> verticalMove (alternateVertical st) 1 st
      V.EvKey (V.KChar 'k') [] -> verticalMove (alternateVertical st) (-1) st
      V.EvKey (V.KChar 'g') [] -> plainMove (Z.moveCursor (0, 0)) st
      V.EvKey (V.KChar 'e') [] -> plainMove lastLineEnd st
      _ -> st

-- r with its replacement character: every character in the selection
-- (or the one under the cursor) becomes that character, newlines
-- untouched, selection kept — helix's replace.
handleReplace :: V.Event -> EdState -> EdState
handleReplace ev st =
  case ev of
    V.EvKey (V.KChar c) [] -> replaceSel c st
    _ -> st

replaceSel :: Char -> EdState -> EdState
replaceSel c st =
  let
    ls = bufferLines st
    (cr, cc) = cursorRC st
    replaceSpan s e l =
      let
        (pre, rest) = T.splitAt s l
        (mid, post) = T.splitAt (e + 1 - s) rest
      in
        pre <> T.map (const c) mid <> post
    spanFor r l = case linewiseRegion st of
      Just (ScreenLineFull lo hi) ->
        if r >= lo && r <= hi && not (T.null l)
          then Just (0, T.length l - 1)
          else Nothing
      Just (ScreenLinePartial (lr, lc) (hr, hc)) ->
        let
          from = if r == lr then lc else 0
          to = if r == hr then hc else T.length l
        in
          if r < lr || r > hr || from >= to
            then Nothing
            else Just (from, to - 1)
      Nothing ->
        case (edSelKind st, edSelAnchor st) of
          (CharSel, Just a) ->
            let
              (loPos, hiPos) = (min a (cr, cc), max a (cr, cc))
              (lr, lc) = loPos
              (hr, hc) = hiPos
            in
              if r < lr || r > hr || T.null l
                then Nothing
                else
                  Just
                    ( if r == lr then lc else 0
                    , if r == hr then min hc (T.length l - 1) else T.length l - 1
                    )
          _ ->
            if r == cr && cc < T.length l
              then Just (cc, cc)
              else Nothing
    replaceLine (r, l) = case spanFor r l of
      Just (s, e) -> replaceSpan s e l
      Nothing -> l
    newLs = map replaceLine (zip [0 ..] ls)
  in
    st
      { edZipper = Z.moveCursor (cr, cc) (Z.textZipper newLs Nothing)
      , edUndo = snapshot st
      , edRedo = []
      , edTouched = True
      , edWantCol = Nothing
      }

-- f/F/t/T with their target character: the crossed span becomes the
-- selection, like the word motions. Search runs across line boundaries.
handleFind :: FindKind -> V.Event -> EdState -> EdState
handleFind kind ev st =
  case ev of
    V.EvKey (V.KChar c) [] -> applyFind kind c st
    _ -> st

applyFind :: FindKind -> Char -> EdState -> EdState
applyFind kind c st =
  let
    pos = cursorRC st
    found = case screenLineActive st of
      Just opts -> fmap (\col -> (fst pos, col)) (findOnScreenLine opts kind c (edZipper st))
      Nothing ->
        let
          ls = bufferLines st
        in
          case kind of
            FindFwd -> findForward ls pos c
            TillFwd -> fmap (stepBack ls) (findForward ls pos c)
            FindBack -> findBackward ls pos c
            TillBack -> fmap (stepFwd ls) (findBackward ls pos c)
  in
    case found of
      Nothing -> st
      Just (r, col) ->
        let
          anchor =
            if edExtend st
              then maybe pos id (edSelAnchor st)
              else pos
        in
          st
            { edZipper = Z.moveCursor (r, col) (edZipper st)
            , edSelAnchor = Just anchor
            , edSelKind = CharSel
            , edWantCol = Nothing
            }

findOnScreenLine :: SoftWrap.WrapOpts -> FindKind -> Char -> Z.TextZipper T.Text -> Maybe Int
findOnScreenLine opts kind c z =
  let
    (_, col) = Z.cursorPosition z
    (start, end) = screenLineBounds opts z
    line = Z.currentLine z
    forwardHit =
      fmap
        (+ (col + 1))
        (T.findIndex (== c) (T.take (end - col - 1) (T.drop (col + 1) line)))
    backwardHit =
      fmap
        (+ start)
        (lastIndexOf c (T.take (col - start) (T.drop start line)))
  in
    case kind of
      FindFwd -> forwardHit
      TillFwd -> fmap (subtract 1) forwardHit
      FindBack -> backwardHit
      TillBack -> fmap (+ 1) backwardHit

-- Word vocabularies ------------------------------------------------------------

data WordClass = SmallWord | BigWord
  deriving (Eq, Show)

data CharClass = ClsSpace | ClsWord | ClsPunct
  deriving (Eq, Show)

-- vi's two vocabularies: `w` steps between runs of identifier characters
-- and runs of punctuation, `W` only between runs of non-blank.
charClass :: WordClass -> Char -> CharClass
charClass cls c
  | Char.isSpace c = ClsSpace
  | otherwise =
      case cls of
        BigWord -> ClsWord
        SmallWord -> if Char.isAlphaNum c || c == '_' then ClsWord else ClsPunct

-- Matching pairs ---------------------------------------------------------------

-- Shared by both keymaps: vi reaches these through % and its text
-- objects, helix through the m menu.

nextPos :: [T.Text] -> (Int, Int) -> Maybe (Int, Int)
nextPos ls (r, c) =
  if c + 1 < T.length (lineAt ls r)
    then Just (r, c + 1)
    else if r + 1 < length ls then Just (r + 1, 0) else Nothing

prevPos :: [T.Text] -> (Int, Int) -> Maybe (Int, Int)
prevPos ls (r, c) =
  if c > 0
    then Just (r, c - 1)
    else if r > 0 then Just (r - 1, max 0 (T.length (lineAt ls (r - 1)) - 1)) else Nothing
matchEnclosing ::
  Char -> Char -> [T.Text] -> (Int, Int) -> Maybe ((Int, Int), (Int, Int))
matchEnclosing open close ls pos =
  let
    charOf (r, c) =
      let
        l = lineAt ls r
      in
        if c >= 0 && c < T.length l then Just (T.index l c) else Nothing
    -- walking back from the cursor, a closer met on the way means one
    -- more opener to skip; the cursor's own cell does not count
    openDelta p ch
      | ch == open = Left ()
      | ch == close && p /= pos = Right 1
      | otherwise = Right 0
    findOpen budget depth p =
      if budget <= (0 :: Int)
        then Nothing
        else
          let
            onward d =
              case prevPos ls p of
                Just prev -> findOpen (budget - 1) d prev
                Nothing -> Nothing
          in
            case fmap (openDelta p) (charOf p) of
              Just (Left ()) -> if depth == 0 then Just p else onward (depth - 1)
              Just (Right d) -> onward (depth + d)
              Nothing -> onward depth
    findClose budget depth p =
      if budget <= (0 :: Int)
        then Nothing
        else
          let
            onward d =
              case nextPos ls p of
                Just next -> findClose (budget - 1) d next
                Nothing -> Nothing
          in
            case charOf p of
              Just ch
                | ch == close && depth == 1 -> Just p
                | ch == close -> onward (depth - 1)
                | ch == open -> onward (depth + 1)
              _ -> onward depth
  in
    do
      o <- findOpen scanBudget (0 :: Int) pos
      c <- findClose scanBudget (0 :: Int) o
      pure (o, c)

scanBudget :: Int
scanBudget = 200000

matchingBracket :: EdState -> Maybe (Int, Int)
matchingBracket ed =
  let
    ls = bufferLines ed
    (row, col) = cursorRC ed
    line = lineAt ls row
    brackets = [('(', ')'), ('[', ']'), ('{', '}')]
    atCol i =
      let
        ch = T.index line i
        hit (o, cl) = o == ch || cl == ch
      in
        case filter hit brackets of
          ((o, cl) : _) -> Just (o, cl, i)
          [] -> Nothing
  in
    case Maybe.mapMaybe atCol [col .. T.length line - 1] of
      [] -> Nothing
      ((o, cl, i) : _) ->
        case matchEnclosing o cl ls (row, i) of
          Just (openPos, closePos) ->
            if openPos == (row, i) then Just closePos else Just openPos
          Nothing -> Nothing

lineAt :: [T.Text] -> Int -> T.Text
lineAt ls r =
  if r >= 0 && r < length ls then ls !! r else ""

findForward :: [T.Text] -> (Int, Int) -> Char -> Maybe (Int, Int)
findForward ls (cr, cc) c =
  case T.findIndex (== c) (T.drop (cc + 1) (lineAt ls cr)) of
    Just i -> Just (cr, cc + 1 + i)
    Nothing ->
      let
        hitIn r = fmap (\i -> (r, i)) (T.findIndex (== c) (lineAt ls r))
      in
        case Maybe.mapMaybe hitIn [cr + 1 .. length ls - 1] of
          (hit : _) -> Just hit
          [] -> Nothing

findBackward :: [T.Text] -> (Int, Int) -> Char -> Maybe (Int, Int)
findBackward ls (cr, cc) c =
  case lastIndexOf c (T.take cc (lineAt ls cr)) of
    Just i -> Just (cr, i)
    Nothing ->
      let
        hitIn r = fmap (\i -> (r, i)) (lastIndexOf c (lineAt ls r))
      in
        case Maybe.mapMaybe hitIn [cr - 1, cr - 2 .. 0] of
          (hit : _) -> Just hit
          [] -> Nothing

lastIndexOf :: Char -> T.Text -> Maybe Int
lastIndexOf c t =
  fmap (\i -> T.length t - 1 - i) (T.findIndex (== c) (T.reverse t))

-- One position earlier / later in document order, for till motions.
stepBack :: [T.Text] -> (Int, Int) -> (Int, Int)
stepBack ls (r, c)
  | c > 0 = (r, c - 1)
  | r > 0 = (r - 1, max 0 (T.length (lineAt ls (r - 1)) - 1))
  | otherwise = (r, c)

stepFwd :: [T.Text] -> (Int, Int) -> (Int, Int)
stepFwd ls (r, c)
  | c + 1 < T.length (lineAt ls r) = (r, c + 1)
  | r + 1 < length ls = (r + 1, 0)
  | otherwise = (r, c)

collapse :: EdState -> EdState
collapse st =
  st {edSelAnchor = Nothing, edExtend = False, edSelKind = CharSel, edWantCol = Nothing}

-- hjkl and arrows: collapse and move, unless v-extend is on.
plainMove :: (Z.TextZipper T.Text -> Z.TextZipper T.Text) -> EdState -> EdState
plainMove f st
  | edExtend st = st {edZipper = f (edZipper st), edWantCol = Nothing}
  | otherwise = (collapse st) {edZipper = f (edZipper st)}

firstNonBlankPlace :: EdState -> Z.TextZipper T.Text -> Z.TextZipper T.Text
firstNonBlankPlace st =
  case screenLineActive st of
    Just opts -> screenLineFirstNonBlank opts
    Nothing ->
      \z ->
        Z.moveCursor
          (fst (Z.cursorPosition z), T.length (T.takeWhile Char.isSpace (Z.currentLine z)))
          z

lineStartPlace :: EdState -> Z.TextZipper T.Text -> Z.TextZipper T.Text
lineStartPlace st =
  case screenLineActive st of
    Just opts -> screenLineStart opts
    Nothing -> Z.gotoBOL

lineEndPlace :: EdState -> Z.TextZipper T.Text -> Z.TextZipper T.Text
lineEndPlace st =
  case screenLineActive st of
    Just opts -> screenLineLastCol BoundOpen opts
    Nothing -> Z.gotoEOL

insertStartPlace :: EdState -> Z.TextZipper T.Text -> Z.TextZipper T.Text
insertStartPlace = firstNonBlankPlace

insertEndPlace :: EdState -> Z.TextZipper T.Text -> Z.TextZipper T.Text
insertEndPlace st =
  case screenLineActive st of
    Just opts -> screenLineEndInsert opts
    Nothing -> Z.gotoEOL

lineStartMove :: EdState -> EdState
lineStartMove st = plainMove (lineStartPlace st) st

lineEndMove :: EdState -> EdState
lineEndMove st = (plainMove (lineEndPlace st) st) {edWantCol = Just WantEnd}

data Vertical = ByBufferLine | ByScreenLine

defaultVertical :: EdState -> Vertical
defaultVertical st =
  case screenLineActive st of
    Just _ -> ByScreenLine
    Nothing -> ByBufferLine

alternateVertical :: EdState -> Vertical
alternateVertical st =
  case screenLineActive st of
    Just _ -> ByBufferLine
    Nothing -> ByScreenLine

verticalMove :: Vertical -> Int -> EdState -> EdState
verticalMove unit n st =
  let
    (z, want) =
      case (unit, wrapOptsOf st) of
        (ByScreenLine, Just opts) ->
          let
            (moved, wanted, _) = screenLineStep BoundOpen opts n (edWantCol st) (edZipper st)
          in
            (moved, wanted)
        _ -> bufferLineStep BoundOpen (wrapOptsOf st) n (edWantCol st) (edZipper st)
    base = if edExtend st then st else collapse st
  in
    base {edZipper = z, edWantCol = Just want}

data Place = Place
  { plMoved :: !Int
  , plLayout :: SoftWrap.LineLayout
  , plBefore :: [SoftWrap.WrapSeg]
  , plSeg :: SoftWrap.WrapSeg
  , plAfter :: [SoftWrap.WrapSeg]
  }

lineSegments :: SoftWrap.LineLayout -> NEL.NonEmpty SoftWrap.WrapSeg
lineSegments layout =
  let
    nonEmptySegs = filter (\s -> SoftWrap.wsStart s < SoftWrap.wsEnd s) (SoftWrap.wrapSegments layout)
  in
    case NEL.nonEmpty nonEmptySegs of
      Just segs -> segs
      Nothing -> NEL.singleton (SoftWrap.screenLineOf layout 0)

firstPlace :: SoftWrap.WrapOpts -> Int -> T.Text -> Place
firstPlace opts moved line =
  let
    layout = SoftWrap.lineLayout opts line
    segs = lineSegments layout
  in
    Place moved layout [] (NEL.head segs) (NEL.tail segs)

lastPlace :: SoftWrap.WrapOpts -> Int -> T.Text -> Place
lastPlace opts moved line =
  let
    layout = SoftWrap.lineLayout opts line
    segs = lineSegments layout
  in
    Place moved layout (reverse (NEL.init segs)) (NEL.last segs) []

placeAt :: SoftWrap.WrapOpts -> T.Text -> Int -> Place
placeAt opts line col =
  let
    layout = SoftWrap.lineLayout opts line
    segs = NEL.toList (lineSegments layout)
    targetRow = SoftWrap.wsScreenRow (SoftWrap.screenLineOf layout col)
  in
    case List.break (\s -> SoftWrap.wsScreenRow s == targetRow) segs of
      (before, seg : after) -> Place 0 layout (reverse before) seg after
      _ -> firstPlace opts 0 line

descend :: SoftWrap.WrapOpts -> Int -> Place -> [T.Text] -> Place
descend opts n place below
  | n <= 0 = place
  | otherwise =
      case (plAfter place, below) of
        (seg : rest, _) ->
          descend opts (n - 1) place {plBefore = plSeg place : plBefore place, plSeg = seg, plAfter = rest} below
        ([], next : more) -> descend opts (n - 1) (firstPlace opts (plMoved place + 1) next) more
        ([], []) -> place

ascend :: SoftWrap.WrapOpts -> Int -> Place -> [T.Text] -> Place
ascend opts n place above
  | n <= 0 = place
  | otherwise =
      case (plBefore place, above) of
        (seg : rest, _) ->
          ascend opts (n - 1) place {plBefore = rest, plSeg = seg, plAfter = plSeg place : plAfter place} above
        ([], prev : more) -> ascend opts (n - 1) (lastPlace opts (plMoved place - 1) prev) more
        ([], []) -> place

segmentLastCol :: CursorBound -> SoftWrap.WrapSeg -> Int
segmentLastCol bound seg =
  case (bound, SoftWrap.wsIsLast seg) of
    (BoundOpen, True) -> SoftWrap.wsEnd seg
    _ -> max (SoftWrap.wsStart seg) (SoftWrap.wsEnd seg - 1)

widthOf :: SoftWrap.WrapOpts -> Int
widthOf opts = max 1 (SoftWrap.woWidth opts)

landingCol :: CursorBound -> SoftWrap.WrapOpts -> WantCol -> Place -> Int
landingCol bound opts want place =
  let
    seg = plSeg place
    lastCol = segmentLastCol bound seg
    w = widthOf opts
  in
    case want of
      WantEnd -> lastCol
      WantCol c ->
        let
          target = SoftWrap.wsScreenRow seg * w + (c `mod` w)
        in
          max (SoftWrap.wsStart seg) (min lastCol (SoftWrap.windowColumnAt (plLayout place) target))

screenLineStep ::
  CursorBound ->
  SoftWrap.WrapOpts ->
  Int ->
  Maybe WantCol ->
  Z.TextZipper T.Text ->
  (Z.TextZipper T.Text, WantCol, Bool)
screenLineStep bound opts delta mWant z =
  let
    w = widthOf opts
    col = snd (Z.cursorPosition z)
    start = placeAt opts (Z.currentLine z) col
    hereVcol = SoftWrap.windowColumn (plLayout start) col
    want = Maybe.fromMaybe (WantCol hereVcol) mWant
    end =
      case compare delta 0 of
        GT -> descend opts delta start (Z.linesBelow z)
        LT -> ascend opts (negate delta) start (Z.linesAbove z)
        EQ -> start
    moved =
      plMoved end /= 0 || SoftWrap.wsScreenRow (plSeg end) /= SoftWrap.wsScreenRow (plSeg start)
    nextWant =
      case want of
        WantEnd -> WantEnd
        WantCol c -> WantCol (SoftWrap.wsScreenRow (plSeg end) * w + (c `mod` w))
  in
    if moved
      then (Z.stepLines (plMoved end) (landingCol bound opts want end) z, nextWant, True)
      else (z, want, False)

bufferLineStep ::
  CursorBound ->
  Maybe SoftWrap.WrapOpts ->
  Int ->
  Maybe WantCol ->
  Z.TextZipper T.Text ->
  (Z.TextZipper T.Text, WantCol)
bufferLineStep bound mOpts delta mWant z =
  let
    col = snd (Z.cursorPosition z)
    here = case mOpts of
      Just opts -> SoftWrap.windowColumn (SoftWrap.lineLayout opts (Z.currentLine z)) col
      Nothing -> col
    want = Maybe.fromMaybe (WantCol here) mWant
    target = Z.stepLines delta 0 z
    line = Z.currentLine target
    len = T.length line
    lastCol =
      case bound of
        BoundOpen -> len
        BoundViNormal -> max 0 (len - 1)
    wanted =
      case want of
        WantEnd -> lastCol
        WantCol c ->
          min lastCol $
            case mOpts of
              Just opts -> SoftWrap.windowColumnAt (SoftWrap.lineLayout opts line) c
              Nothing -> c
  in
    if fst (Z.cursorPosition target) == fst (Z.cursorPosition z)
      then (z, want)
      else (Z.stepLines 0 wanted target, want)

cursorSegment :: SoftWrap.WrapOpts -> Z.TextZipper T.Text -> (SoftWrap.LineLayout, SoftWrap.WrapSeg)
cursorSegment opts z =
  let
    layout = SoftWrap.lineLayout opts (Z.currentLine z)
  in
    (layout, SoftWrap.screenLineOf layout (snd (Z.cursorPosition z)))

screenLineStart :: SoftWrap.WrapOpts -> Z.TextZipper T.Text -> Z.TextZipper T.Text
screenLineStart opts z =
  Z.moveCursor (fst (Z.cursorPosition z), SoftWrap.wsStart (snd (cursorSegment opts z))) z

screenLineFirstNonBlank :: SoftWrap.WrapOpts -> Z.TextZipper T.Text -> Z.TextZipper T.Text
screenLineFirstNonBlank opts z =
  let
    seg = snd (cursorSegment opts z)
    start = SoftWrap.wsStart seg
    end = SoftWrap.wsEnd seg
    inside = T.take (end - start) (T.drop start (Z.currentLine z))
    col = start + T.length (T.takeWhile Char.isSpace inside)
    capped = if SoftWrap.wsIsLast seg then col else min col (max start (end - 1))
  in
    Z.moveCursor (fst (Z.cursorPosition z), capped) z

screenLineLastCol :: CursorBound -> SoftWrap.WrapOpts -> Z.TextZipper T.Text -> Z.TextZipper T.Text
screenLineLastCol bound opts z =
  Z.moveCursor (fst (Z.cursorPosition z), segmentLastCol bound (snd (cursorSegment opts z))) z

screenLineEndInsert :: SoftWrap.WrapOpts -> Z.TextZipper T.Text -> Z.TextZipper T.Text
screenLineEndInsert opts z =
  let
    (row, col) = Z.cursorPosition z
    layout = SoftWrap.lineLayout opts (Z.currentLine z)
  in
    Z.moveCursor (row, SoftWrap.screenLineEnd layout (Z.currentLine z) col) z

screenLineMid :: CursorBound -> SoftWrap.WrapOpts -> Z.TextZipper T.Text -> Z.TextZipper T.Text
screenLineMid bound opts z =
  let
    (layout, seg) = cursorSegment opts z
    width = widthOf opts
    target = SoftWrap.wsScreenRow seg * width + width `div` 2
    col = SoftWrap.windowColumnAt layout target
  in
    Z.moveCursor
      (fst (Z.cursorPosition z), max (SoftWrap.wsStart seg) (min (segmentLastCol bound seg) col))
      z

screenLineBounds :: SoftWrap.WrapOpts -> Z.TextZipper T.Text -> (Int, Int)
screenLineBounds opts z =
  let
    seg = snd (cursorSegment opts z)
  in
    (SoftWrap.wsStart seg, SoftWrap.wsEnd seg)

-- Word motions: the traversed span becomes the selection (anchor at the
-- old cursor), matching helix's selection-first model.
selectMove :: (Z.TextZipper T.Text -> Z.TextZipper T.Text) -> EdState -> EdState
selectMove f st =
  let
    oldPos = cursorRC st
    anchor =
      if edExtend st
        then maybe oldPos id (edSelAnchor st)
        else oldPos
  in
    st
      { edZipper = f (edZipper st)
      , edSelAnchor = Just anchor
      , edSelKind = CharSel
      , edWantCol = Nothing
      }

toggleExtend :: EdState -> EdState
toggleExtend st
  | edExtend st = st {edExtend = False}
  | otherwise =
      st
        { edExtend = True
        , edSelAnchor =
            case edSelAnchor st of
              Just a -> Just a
              Nothing -> Just (cursorRC st)
        }

-- The whole buffer as a line-wise selection, helix's %.
selectWholeFile :: EdState -> EdState
selectWholeFile st =
  let
    lastRow = max 0 (bufferLineCount st - 1)
  in
    st
      { edZipper = Z.moveCursor (lastRow, 0) (edZipper st)
      , edSelAnchor = Just (0, 0)
      , edSelKind = LineSel
      , edWantCol = Nothing
      }

-- First x selects the current line; each further x extends downward.
selectLine :: EdState -> EdState
selectLine st =
  let
    stepped (z, want) = st {edZipper = z, edWantCol = Just want}
    oneLineDown = stepped (bufferLineStep BoundOpen (wrapOptsOf st) 1 (edWantCol st) (edZipper st))
  in
    case (edSelKind st, edSelAnchor st, screenLineActive st) of
      (ScreenLineSel, Just _, Just opts) ->
        let
          (z, want, _) = screenLineStep BoundOpen opts 1 (edWantCol st) (edZipper st)
        in
          stepped (z, want)
      (LineSel, Just _, _) -> oneLineDown
      (_, _, Just opts) ->
        st
          { edSelAnchor = Just (fst (cursorRC st), SoftWrap.wsStart (snd (cursorSegment opts (edZipper st))))
          , edSelKind = ScreenLineSel
          }
      _ ->
        st
          { edSelAnchor = Just (fst (cursorRC st), 0)
          , edSelKind = LineSel
          }

-- Open an insert session: mode, undo snapshot, and a fresh recording so
-- '.' can replay it later.
beginInsert :: InsertEntry -> EdState -> EdState
beginInsert entry st =
  st
    { edMode = Insert
    , edInsertEntry = Just entry
    , edRecording = []
    , edUndo = snapshot st
    , edRedo = []
    , edTouched = True
    }

enterInsert ::
  InsertEntry -> (Z.TextZipper T.Text -> Z.TextZipper T.Text) -> EdState -> EdState
enterInsert entry place st =
  beginInsert entry (collapse st) {edZipper = place (edZipper st)}

-- Replay the last insert session where the cursor stands now: re-enter
-- the same way, re-type the same keys, land back in normal mode.
repeatInsert :: EdState -> EdState
repeatInsert st =
  case edLastInsert st of
    Nothing -> st
    Just (entry, evs) ->
      let
        entered = case entry of
          EntryI -> enterInsert EntryI id st
          EntryAppend -> enterInsert EntryAppend Z.moveRight st
          EntryBOL -> enterInsert EntryBOL (insertStartPlace st) st
          EntryEOL -> enterInsert EntryEOL (insertEndPlace st) st
          EntryBelow -> openLine 1 st
          EntryAbove -> openLine 0 st
          EntryChange -> changeSel st
        replayOne acc ev = case handleInsert ev acc of
          InsertHandled next -> next
          InsertExit next -> next
          InsertUnhandled -> acc
        typed = foldl replayOne entered evs
      in
        typed
          { edMode = Normal
          , edInsertEntry = Nothing
          , edLastInsert = edLastInsert st
          }

halfOpenText :: [T.Text] -> (Int, Int) -> (Int, Int) -> T.Text
halfOpenText ls (lr, lc) (hr, hc) =
  if lr == hr
    then T.take (hc - lc) (T.drop lc (lineAt ls lr))
    else
      T.intercalate
        "\n"
        ( T.drop lc (lineAt ls lr)
            : map (lineAt ls) [lr + 1 .. hr - 1]
            ++ [T.take hc (lineAt ls hr)]
        )

deleteHalfOpen :: (Int, Int) -> (Int, Int) -> EdState -> EdState
deleteHalfOpen (lr, lc) (hr, hc) st =
  let
    ls = bufferLines st
    joined = T.take lc (lineAt ls lr) <> T.drop hc (lineAt ls hr)
    kept = take lr ls ++ [joined] ++ drop (hr + 1) ls
  in
    (collapse st)
      { edZipper = Z.moveCursor (lr, min lc (T.length joined)) (Z.textZipper kept Nothing)
      , edUndo = snapshot st
      , edRedo = []
      , edTouched = True
      }

deleteSel :: EdState -> EdState
deleteSel st =
  case linewiseRegion st of
    Just (ScreenLineFull lo hi) -> replaceRows lo hi [] st
    Just (ScreenLinePartial from to) -> deleteHalfOpen from to st
    Nothing ->
      case charSpanToAct st of
        Just (lo, hi) -> deleteCharRange lo hi st
        Nothing -> withUndo Z.deleteChar st

changeSel :: EdState -> EdState
changeSel st =
  case linewiseRegion st of
    Just (ScreenLineFull lo hi) -> beginInsert EntryChange (replaceRows lo hi [""] st)
    Just (ScreenLinePartial from to) -> beginInsert EntryChange (deleteHalfOpen from to st)
    Nothing ->
      case charSpanToAct st of
        Just (lo, hi) -> beginInsert EntryChange (deleteCharRange lo hi st)
        Nothing -> beginInsert EntryChange (withUndo Z.deleteChar st)

-- The span d/c should act on: a char selection wider than the bare
-- cursor. A collapsed selection acts like plain d/c on one character.
charSpanToAct :: EdState -> Maybe ((Int, Int), (Int, Int))
charSpanToAct st =
  case charSelection st of
    Just (lo, hi) | lo /= hi -> Just (lo, hi)
    _ -> Nothing

-- Remove the inclusive character span, joining lines when it crosses
-- newlines; the cursor lands where the span began.
deleteCharRange :: (Int, Int) -> (Int, Int) -> EdState -> EdState
deleteCharRange (lr, lc) (hr, hc) st =
  let
    ls = bufferLines st
    joined = T.take lc (lineAt ls lr) <> T.drop (hc + 1) (lineAt ls hr)
    kept0 = take lr ls ++ [joined] ++ drop (hr + 1) ls
    kept = if null kept0 then [""] else kept0
    row = min lr (length kept - 1)
    col = min lc (T.length (lineAt kept row))
  in
    (collapse st)
      { edZipper = Z.moveCursor (row, col) (Z.textZipper kept Nothing)
      , edUndo = snapshot st
      , edRedo = []
      , edTouched = True
      }

-- Swap rows [a..b] for the given replacement, landing the cursor at the
-- start of the replaced region.
replaceRows :: Int -> Int -> [T.Text] -> EdState -> EdState
replaceRows a b repl st =
  let
    ls = bufferLines st
    kept0 = take a ls ++ repl ++ drop (b + 1) ls
    kept = if null kept0 then [""] else kept0
    row = min a (length kept - 1)
  in
    (collapse st)
      { edZipper = Z.moveCursor (row, 0) (Z.textZipper kept Nothing)
      , edUndo = snapshot st
      , edRedo = []
      , edTouched = True
      }

openLine :: Int -> EdState -> EdState
openLine offset st =
  let
    ls = bufferLines st
    row = fst (cursorRC st) + offset
    opened = take row ls ++ [""] ++ drop row ls
    entry = if offset == 1 then EntryBelow else EntryAbove
  in
    beginInsert
      entry
      (collapse st) {edZipper = Z.moveCursor (row, 0) (Z.textZipper opened Nothing)}

-- The rows a selection covers, else just the cursor's row.
selRowSpan :: EdState -> (Int, Int)
selRowSpan st =
  let
    cr = fst (cursorRC st)
  in
    case edSelAnchor st of
      Just (ar, _) -> (min ar cr, max ar cr)
      Nothing -> (cr, cr)

-- Join the selected lines into one (or the current line with the next),
-- one space at each seam, leading whitespace of continuation lines
-- dropped — and when the first line is a comment, the joined lines shed
-- their own comment leaders instead of dragging them mid-sentence. The
-- cursor lands on the first seam.
joinLines :: EdState -> EdState
joinLines st =
  let
    ls = bufferLines st
    (lo, hi0) = selRowSpan st
    hi = if hi0 > lo then hi0 else min (lo + 1) (length ls - 1)
    mLeader = lineLeader (lineAt ls lo)
    stripNext nxt =
      let
        b = T.stripStart nxt
      in
        case mLeader of
          Just leader
            | leader `T.isPrefixOf` b ->
                T.stripStart (T.drop (T.length leader) b)
          _ -> b
    joinTwo acc nxt =
      let
        a = T.stripEnd acc
        b = stripNext nxt
      in
        if T.null b then a else if T.null a then b else a <> " " <> b
    joined = foldl joinTwo (lineAt ls lo) (map (lineAt ls) [lo + 1 .. hi])
    kept = take lo ls ++ [joined] ++ drop (hi + 1) ls
    col = min (T.length (T.stripEnd (lineAt ls lo))) (T.length joined)
  in
    if hi <= lo
      then st
      else
        (collapse st)
          { edZipper = Z.moveCursor (lo, col) (Z.textZipper kept Nothing)
          , edUndo = snapshot st
          , edRedo = []
          , edTouched = True
          }

indentWidth :: Int
indentWidth = 2

-- Indent or unindent the selected lines (or the cursor's line): > adds
-- the indent width, < removes up to that much leading space. Blank lines
-- are left alone, and the selection survives so it can be repeated.
indentLines :: Int -> EdState -> EdState
indentLines dir st =
  let
    ls = bufferLines st
    (lo, hi) = selRowSpan st
    pad = T.replicate indentWidth " "
    adjust l
      | T.null (T.strip l) = l
      | dir > 0 = pad <> l
      | otherwise =
          T.drop (min indentWidth (T.length (T.takeWhile (== ' ') l))) l
    keepOrAdjust (r, l) = if r >= lo && r <= hi then adjust l else l
    kept = map keepOrAdjust (zip [0 ..] ls)
    (cr, cc) = cursorRC st
    newCol = min cc (T.length (lineAt kept cr))
  in
    st
      { edZipper = Z.moveCursor (cr, newCol) (Z.textZipper kept Nothing)
      , edUndo = snapshot st
      , edRedo = []
      , edTouched = True
      , edWantCol = Nothing
      }

reflowWidth :: Int
reflowWidth = 80

commentLeaders :: [T.Text]
commentLeaders = ["-- |", "///", "--", "//", ";;", "#", ";"]

lineLeader :: T.Text -> Maybe T.Text
lineLeader l =
  List.find
    (`T.isPrefixOf` T.dropWhile (\c -> c == ' ' || c == '\t') l)
    commentLeaders

-- The indentation-plus-comment-leader prefix a reflowed line should keep.
linePrefix :: T.Text -> T.Text
linePrefix l =
  let
    ws = T.takeWhile (\c -> c == ' ' || c == '\t') l
  in
    case lineLeader l of
      Just leader -> ws <> leader <> " "
      Nothing -> ws

-- The line's text with indentation and any comment leader stripped.
lineContent :: T.Text -> T.Text
lineContent l =
  let
    rest = T.dropWhile (\c -> c == ' ' || c == '\t') l
  in
    case lineLeader l of
      Just leader -> T.stripStart (T.drop (T.length leader) rest)
      Nothing -> rest

-- Rewrap the selected lines — or, with no selection, the contiguous run
-- of same-prefixed lines around the cursor — to reflowWidth columns,
-- keeping the first line's indentation and comment leader on every
-- produced line.
reflow :: EdState -> EdState
reflow st =
  let
    ls = bufferLines st
    cr = fst (cursorRC st)
    (lo, hi) = case edSelAnchor st of
      Just _ -> selRowSpan st
      Nothing -> paragraphAround ls cr
    prefix = linePrefix (lineAt ls lo)
    allWords = concatMap (T.words . lineContent . lineAt ls) [lo .. hi]
    target = max 20 (reflowWidth - T.length prefix)
    newRows = case greedyWrap target allWords of
      [] -> [T.stripEnd prefix]
      packed -> map (\ws -> T.stripEnd (prefix <> T.unwords ws)) packed
    kept = take lo ls ++ newRows ++ drop (hi + 1) ls
  in
    (collapse st)
      { edZipper = Z.moveCursor (lo, 0) (Z.textZipper kept Nothing)
      , edUndo = snapshot st
      , edRedo = []
      , edTouched = True
      }

-- Contiguous non-blank neighbours sharing the cursor line's exact prefix.
paragraphAround :: [T.Text] -> Int -> (Int, Int)
paragraphAround ls cr =
  let
    p = linePrefix (lineAt ls cr)
    ok r =
      r >= 0
        && r < length ls
        && linePrefix (lineAt ls r) == p
        && not (T.null (T.strip (lineAt ls r)))
    up r = if ok (r - 1) then up (r - 1) else r
    down r = if ok (r + 1) then down (r + 1) else r
  in
    if ok cr then (up cr, down cr) else (cr, cr)

greedyWrap :: Int -> [T.Text] -> [[T.Text]]
greedyWrap w =
  let
    grab _ acc [] = (acc, [])
    grab n acc (y : ys)
      | n + 1 + T.length y <= w = grab (n + 1 + T.length y) (y : acc) ys
      | otherwise = (acc, y : ys)
    go [] = []
    go (x : xs) =
      let
        (line, rest) = grab (T.length x) [x] xs
      in
        reverse line : go rest
  in
    go

-- Swap the case of every letter in the selection (char- or line-wise), or
-- of the char under the cursor.
toggleCase :: EdState -> EdState
toggleCase =
  let
    flipChar c
      | Char.isUpper c = Char.toLower c
      | Char.isLower c = Char.toUpper c
      | otherwise = c
  in
    mapSelChars flipChar

-- Rewrite every character of the selection (char- or line-wise), or the
-- char under the cursor, through the given function. Length never
-- changes, so the cursor and the selection both survive in place. vi's
-- gu/gU ride on this alongside helix's ~.
mapSelChars :: (Char -> Char) -> EdState -> EdState
mapSelChars f st =
  let
    (cr, cc) = cursorRC st
    ls = bufferLines st
    ((lr, lc), (hr, hcExclusive)) =
      case linewiseRegion st of
        Just (ScreenLineFull lo hi) -> ((lo, 0), (hi, T.length (lineAt ls hi)))
        Just (ScreenLinePartial from to) -> (from, to)
        Nothing ->
          case charSelection st of
            Just (from, (hr0, hc0)) -> (from, (hr0, hc0 + 1))
            Nothing -> ((cr, cc), (cr, cc + 1))
    flipSpan s e l =
      let
        (pre, rest) = T.splitAt s l
        (mid, post) = T.splitAt (e - s) rest
      in
        pre <> T.map f mid <> post
    flipLine (r, l)
      | r < lr || r > hr = l
      | otherwise =
          flipSpan
            (if r == lr then lc else 0)
            (if r == hr then hcExclusive else T.length l)
            l
    newLs = map flipLine (zip [0 ..] ls)
  in
    st
      { edZipper = Z.moveCursor (cr, cc) (Z.textZipper newLs Nothing)
      , edUndo = snapshot st
      , edRedo = []
      , edTouched = True
      , edWantCol = Nothing
      }

undo :: EdState -> EdState
undo st =
  case edUndo st of
    [] -> st
    z : zs ->
      (collapse st)
        { edZipper = z
        , edUndo = zs
        , edRedo = take undoDepth (edZipper st : edRedo st)
        }

redo :: EdState -> EdState
redo st =
  case edRedo st of
    [] -> st
    z : zs ->
      (collapse st)
        { edZipper = z
        , edRedo = zs
        , edUndo = take undoDepth (edZipper st : edUndo st)
        }

data InsertResult
  = InsertHandled EdState
  | InsertExit EdState
  | InsertUnhandled

handleInsert :: V.Event -> EdState -> InsertResult
handleInsert ev st =
  let
    edit f =
      InsertHandled
        st {edZipper = f (edZipper st), edRecording = ev : edRecording st, edWantCol = Nothing}
    editVertical n =
      InsertHandled
        (verticalMove (defaultVertical st) n st) {edRecording = ev : edRecording st}
  in
    case ev of
      V.EvKey V.KEsc [] ->
        InsertExit
          st
            { edMode = Normal
            , edLastInsert =
                case edInsertEntry st of
                  Just entry -> Just (entry, reverse (edRecording st))
                  Nothing -> edLastInsert st
            , edInsertEntry = Nothing
            }
      V.EvKey (V.KChar '\t') [] -> edit (Z.insertMany "  ")
      V.EvKey (V.KChar c) [] -> edit (Z.insertChar c)
      V.EvKey V.KEnter [] -> edit Z.breakLine
      V.EvKey V.KBS [] -> edit Z.deletePrevChar
      V.EvKey V.KDel [] -> edit Z.deleteChar
      V.EvKey V.KLeft [] -> edit Z.moveLeft
      V.EvKey V.KRight [] -> edit Z.moveRight
      V.EvKey V.KUp [] -> editVertical (-1)
      V.EvKey V.KDown [] -> editVertical 1
      V.EvPaste bytes -> edit (Z.insertMany (TE.decodeUtf8Lenient bytes))
      _ -> InsertUnhandled

-- Word motions. Forward motions land the cursor on the last character of
-- the crossed span (so `w` selects through the whitespace before the next
-- word), hopping to an adjacent line's edge when the line runs out.
wordStartsIn :: T.Text -> [Int]
wordStartsIn t =
  let
    isStart i =
      wordChar (T.index t i)
        && (i == 0 || not (wordChar (T.index t (i - 1))))
  in
    filter isStart [0 .. T.length t - 1]

wordForwardSel :: Z.TextZipper T.Text -> Z.TextZipper T.Text
wordForwardSel z =
  let
    t = Z.currentLine z
    (row, col) = Z.cursorPosition z
    -- land on the char before a word start, but only if that is real
    -- forward progress — from the space right before a word the first
    -- candidate is the cursor itself, and the next word is the target
    targets = filter (> col) (map (subtract 1) (wordStartsIn t))
  in
    case targets of
      (i : _) -> Z.moveCursor (row, i) z
      [] ->
        if col < T.length t - 1
          then Z.gotoEOL z
          else Z.moveCursor (row + 1, 0) z

wordEndSel :: Z.TextZipper T.Text -> Z.TextZipper T.Text
wordEndSel z =
  let
    t = Z.currentLine z
    (row, col) = Z.cursorPosition z
    len = T.length t
    isEnd i =
      wordChar (T.index t i)
        && (i == len - 1 || not (wordChar (T.index t (i + 1))))
    ends = filter isEnd [col + 1 .. len - 1]
  in
    case ends of
      (i : _) -> Z.moveCursor (row, i) z
      [] -> Z.moveCursor (row + 1, 0) z

wordBackSel :: Z.TextZipper T.Text -> Z.TextZipper T.Text
wordBackSel z =
  let
    t = Z.currentLine z
    (row, col) = Z.cursorPosition z
    starts = filter (< col) (wordStartsIn t)
  in
    case reverse starts of
      (i : _) -> Z.moveCursor (row, i) z
      [] -> if row > 0 then Z.gotoEOL (Z.moveUp z) else z

wordChar :: Char -> Bool
wordChar = not . Char.isSpace

-- The m menu ----------------------------------------------------------------------

-- helix's match mode. mm jumps to the other half of the pair the cursor
-- is on; ms, md and mr add, remove and swap the pair around it; mi and
-- ma select what is inside or around it.
-- One table: what each key does, and what the reminder on screen says it
-- does. Two lists would drift, and a menu that lies about itself is
-- worse than none.
matchMenu :: [(Char, T.Text, EdState -> EdState)]
matchMenu =
  [
    ( 'm'
    , "matching bracket"
    , \st -> maybe st (\pos -> plainMove (Z.moveCursor pos) st) (matchingBracket st)
    )
  , ('s', "surround with", \st -> st {edPending = PendingSurround SurroundAdd})
  , ('d', "delete surround", \st -> st {edPending = PendingSurround SurroundDelete})
  , ('r', "replace surround", \st -> st {edPending = PendingSurround SurroundReplace})
  , ('i', "select inside", \st -> st {edPending = PendingObject ObjInside})
  , ('a', "select around", \st -> st {edPending = PendingObject ObjAround})
  ]

handleMatch :: V.Event -> EdState -> EdState
handleMatch ev st =
  case ev of
    V.EvKey (V.KChar c) []
      | ((_, _, act) : _) <- filter (\(k, _, _) -> k == c) matchMenu -> act st
    _ -> st

handleSurround :: SurroundAct -> V.Event -> EdState -> EdState
handleSurround act ev st =
  case ev of
    V.EvKey (V.KChar c) [] ->
      case act of
        SurroundAdd -> surroundAdd c st
        SurroundDelete -> surroundDelete c st
        -- mr needs both halves of the question before it can answer
        SurroundReplace -> st {edPending = PendingSurroundTo c}
    _ -> st

handleSurroundTo :: Char -> V.Event -> EdState -> EdState
handleSurroundTo from ev st =
  case ev of
    V.EvKey (V.KChar to) [] -> surroundReplace from to st
    _ -> st

handleObject :: ObjSide -> V.Event -> EdState -> EdState
handleObject side ev st =
  case ev of
    V.EvKey (V.KChar 'w') [] -> selectRun side SmallWord st
    V.EvKey (V.KChar 'W') [] -> selectRun side BigWord st
    V.EvKey (V.KChar c) [] ->
      case enclosingFor c st of
        Just (open, close) -> selectPair side open close st
        Nothing -> st
    _ -> st

-- miw takes the run of like characters under the cursor; maw takes the
-- whitespace after it as well, or before it when the run ends the line.
selectRun :: ObjSide -> WordClass -> EdState -> EdState
selectRun side cls st =
  let
    (row, col) = cursorRC st
    line = lineAt (bufferLines st) row
    len = T.length line
    classAt i = charClass cls (T.index line i)
    here = if col < len then classAt col else ClsSpace
    runTo step i =
      if i >= 0 && i < len && classAt i == here
        then runTo step (i + step)
        else i - step
    lo = if col < len then runTo (-1) col else col
    hi = if col < len then runTo 1 col else col
    after j = if j + 1 < len && classAt (j + 1) == ClsSpace then after (j + 1) else j
    before j = if j - 1 >= 0 && classAt (j - 1) == ClsSpace then before (j - 1) else j
    (a, b) = case side of
      ObjInside -> (lo, hi)
      ObjAround ->
        let
          grown = after hi
        in
          if grown /= hi then (lo, grown) else (before lo, hi)
  in
    if len == 0
      then st
      else
        st
          { edZipper = Z.moveCursor (row, b) (edZipper st)
          , edSelAnchor = Just (row, a)
          , edSelKind = CharSel
          , edExtend = False
          , edWantCol = Nothing
          }

-- The two halves a character asks for. Either side names the pair, and
-- anything that is not a bracket stands for itself, which is how the
-- quotes come out right.
pairChars :: Char -> (Char, Char)
pairChars c =
  case c of
    '(' -> ('(', ')')
    ')' -> ('(', ')')
    'b' -> ('(', ')')
    '[' -> ('[', ']')
    ']' -> ('[', ']')
    '{' -> ('{', '}')
    '}' -> ('{', '}')
    'B' -> ('{', '}')
    '<' -> ('<', '>')
    '>' -> ('<', '>')
    _ -> (c, c)

-- Where the pair around the cursor sits.
--
-- Brackets nest, so finding one means counting; a quote does not nest
-- and cannot be told apart from its own partner, so its pairs are taken
-- in order along the line and the cursor picks the one it is in.
enclosingFor :: Char -> EdState -> Maybe ((Int, Int), (Int, Int))
enclosingFor c st =
  let
    ls = bufferLines st
    pos = cursorRC st
    (open, close) = pairChars c
  in
    if open /= close
      then matchEnclosing open close ls pos
      else
        -- only the three that actually delimit anything. Falling through
        -- to "it stands for itself" would make miw hunt for the letter w
        -- and hand back whatever it found between two of them.
        if c `elem` quoteChars
          then enclosingQuote open ls pos
          else Nothing

quoteChars :: String
quoteChars = "\"'`"

enclosingQuote :: Char -> [T.Text] -> (Int, Int) -> Maybe ((Int, Int), (Int, Int))
enclosingQuote q ls (r, c) =
  let
    line = lineAt ls r
    at = filter (\i -> T.index line i == q) [0 .. T.length line - 1]
    couples xs =
      case xs of
        (a : b : rest) -> (a, b) : couples rest
        _ -> []
    holding (a, b) = c >= a && c <= b
  in
    case filter holding (couples at) of
      ((a, b) : _) -> Just ((r, a), (r, b))
      [] -> Nothing

-- Rewrite the buffer and put the cursor down, keeping undo.
reshapeTo :: [T.Text] -> (Int, Int) -> EdState -> EdState
reshapeTo ls pos st =
  st
    { edZipper =
        Z.moveCursor pos (Z.textZipper (if null ls then [""] else ls) Nothing)
    , edUndo = snapshot st
    , edRedo = []
    , edTouched = True
    , edWantCol = Nothing
    }

withLine :: Int -> (T.Text -> T.Text) -> [T.Text] -> [T.Text]
withLine r f ls = take r ls ++ [f (lineAt ls r)] ++ drop (r + 1) ls

insertAt :: Int -> Int -> Char -> [T.Text] -> [T.Text]
insertAt r c ch =
  withLine r (\l -> T.take c l <> T.singleton ch <> T.drop c l)

replaceAt :: Int -> Int -> Char -> [T.Text] -> [T.Text]
replaceAt r c ch =
  withLine r (\l -> T.take c l <> T.singleton ch <> T.drop (c + 1) l)

dropAt :: Int -> Int -> [T.Text] -> [T.Text]
dropAt r c = withLine r (\l -> T.take c l <> T.drop (c + 1) l)

surroundAdd :: Char -> EdState -> EdState
surroundAdd c st =
  case charSelection st of
    Nothing -> st
    Just ((lr, lc), (hr, hc)) ->
      let
        (open, close) = pairChars c
        -- the closer goes in first: putting the opener in ahead of it
        -- would shift where it belongs and the pair would land crooked
        ls =
          insertAt lr lc open (insertAt hr (hc + 1) close (bufferLines st))
        -- and on one line the opener has pushed the closer along again
        closeCol = if lr == hr then hc + 2 else hc + 1
        moved = reshapeTo ls (hr, closeCol) st
      in
        moved {edSelAnchor = Just (lr, lc), edSelKind = CharSel}

surroundDelete :: Char -> EdState -> EdState
surroundDelete c st =
  case enclosingFor c st of
    Nothing -> st
    Just ((orow, ocol), (crow, ccol)) ->
      let
        ls = dropAt orow ocol (dropAt crow ccol (bufferLines st))
        (r, cc) = cursorRC st
        -- losing the opener slides everything after it on that line left
        col = if r == orow && cc > ocol then cc - 1 else cc
      in
        collapse (reshapeTo ls (r, max 0 col) st)

surroundReplace :: Char -> Char -> EdState -> EdState
surroundReplace from to st =
  case enclosingFor from st of
    Nothing -> st
    Just ((orow, ocol), (crow, ccol)) ->
      let
        (open, close) = pairChars to
        ls = replaceAt orow ocol open (replaceAt crow ccol close (bufferLines st))
      in
        collapse (reshapeTo ls (cursorRC st) st)

-- mi takes what is between the delimiters, ma takes them with it. An
-- empty pair has nothing inside, so mi there only moves the cursor.
selectPair :: ObjSide -> (Int, Int) -> (Int, Int) -> EdState -> EdState
selectPair side (orow, ocol) (crow, ccol) st =
  let
    inner = ((orow, ocol + 1), (crow, ccol - 1))
    span' = case side of
      ObjAround -> Just ((orow, ocol), (crow, ccol))
      ObjInside ->
        if orow == crow && ocol + 1 > ccol - 1
          then Nothing
          else Just inner
  in
    case span' of
      Nothing ->
        collapse st {edZipper = Z.moveCursor (orow, ocol + 1) (edZipper st)}
      Just (anchor, headPos) ->
        st
          { edZipper = Z.moveCursor headPos (edZipper st)
          , edSelAnchor = Just anchor
          , edSelKind = CharSel
          , edExtend = False
          , edWantCol = Nothing
          }

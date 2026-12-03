module Remax.SoftWrap
  ( LineBreak (..)
  , BreakIndent (..)
  , ScreenLineMode (..)
  , WrapOpts (..)
  , defaultWrapOpts
  , RowLayout (..)
  , WrapSeg (..)
  , LineLayout
  , displayWidthAt
  , expandTabsAt
  , takeDisplayWidth
  , breakIndent
  , lineLayout
  , windowColumn
  , windowColumnEnd
  , windowColumnAt
  , fillerBefore
  , wrapSegments
  , rowScreenHeight
  , screenLineOf
  , screenLineEnd
  , cursorScreenPos
  , RowEnd (..)
  , SoftRow (..)
  , softRows
  , cursorSoftRow
  , rowsFrom
  ) where

import Data.Array.Unboxed ((!))
import Data.Array.Unboxed qualified as UArray
import Data.Char qualified as Char
import Data.List qualified as List
import Data.List.NonEmpty qualified as NEL
import Data.Text qualified as T
import Graphics.Vty qualified as V

data LineBreak = HardWrap | WordBreak
  deriving (Eq, Show)

data BreakIndent = NoBreakIndent | HangBreakIndent
  deriving (Eq, Show)

data ScreenLineMode = ScreenLineOff | ScreenLineOn
  deriving (Eq, Show)

data WrapOpts = WrapOpts
  { woWidth :: !Int
  , woTabstop :: !Int
  , woLinebreak :: !LineBreak
  , woBreakIndent :: !BreakIndent
  }
  deriving (Eq, Show)

defaultWrapOpts :: Int -> WrapOpts
defaultWrapOpts w =
  WrapOpts
    { woWidth = max 1 w
    , woTabstop = 4
    , woLinebreak = WordBreak
    , woBreakIndent = NoBreakIndent
    }

data RowLayout
  = LineRows
  | WrappedRows !WrapOpts !ScreenLineMode
  deriving (Eq, Show)

data WrapSeg = WrapSeg
  { wsStart :: !Int
  , wsEnd :: !Int
  , wsScreenRow :: !Int
  , wsLeadCols :: !Int
  , wsStartVcol :: !Int
  , wsIsLast :: !Bool
  }
  deriving (Eq, Show)

data LineLayout = LineLayout
  { llWidth :: !Int
  , llLength :: !Int
  , llGlyph :: !(UArray.UArray Int Int)
  , llClusterEnd :: !(UArray.UArray Int Int)
  , llFiller :: !(UArray.UArray Int Int)
  , llLead :: !(UArray.UArray Int Int)
  }

data Cluster = Cluster
  { clStart :: !Int
  , clEnd :: !Int
  , clChar :: !Char
  }

data Placed = Placed
  { plCluster :: !Cluster
  , plGlyph :: !Int
  , plFiller :: !Int
  , plLead :: !Int
  , plAfter :: !Int
  }

data Cut = Cut
  { cutRanges :: [(Int, Int)]
  , cutStart :: !Int
  , cutRows :: !Int
  }

displayWidthAt :: Int -> Int -> Char -> Int
displayWidthAt tabstop vcol ch =
  let
    ts = max 1 tabstop
  in
    if ch == '\t' then ts - (vcol `mod` ts) else V.safeWcwidth ch

expandTabsAt :: Int -> Int -> T.Text -> (T.Text, Int)
expandTabsAt tabstop vcol text =
  let
    step col ch =
      let
        width = displayWidthAt tabstop col ch
      in
        (col + width, if ch == '\t' then replicate width ' ' else [ch])
    (final, pieces) = List.mapAccumL step vcol (T.unpack text)
  in
    (T.pack (concat pieces), final)

takeDisplayWidth :: Int -> T.Text -> T.Text
takeDisplayWidth budget text =
  let
    go used n cs =
      case cs of
        [] -> n
        c : rest ->
          let
            w = V.safeWcwidth c
          in
            if used + w > budget && w > 0 then n else go (used + w) (n + 1) rest
  in
    if budget <= 0 then T.empty else T.take (go 0 0 (T.unpack text)) text

breakIndent :: Int -> Int -> T.Text -> Int
breakIndent width tabstop text =
  let
    blanks = T.takeWhile (\c -> c == ' ' || c == '\t') text
    indent = T.foldl' (\col c -> col + displayWidthAt tabstop col c) 0 blanks
    limit = width - 20
  in
    if indent > limit then max 0 limit else indent

isBreakChar :: Char -> Bool
isBreakChar c = c `elem` (" \t!@*-+;:,./?" :: String)

clusters :: T.Text -> [Cluster]
clusters text =
  let
    isMark c = c /= '\t' && V.safeWcwidth c == 0
    go start cs =
      case cs of
        [] -> []
        c : rest ->
          let
            (marks, others) = span isMark rest
            end = start + 1 + length marks
          in
            Cluster start end c : go end others
  in
    go 0 (T.unpack text)

lineLayout :: WrapOpts -> T.Text -> LineLayout
lineLayout opts text =
  let
    w = max 1 (woWidth opts)
    tabstop = max 1 (woTabstop opts)
    len = T.length text
    hang = case woBreakIndent opts of
      NoBreakIndent -> 0
      HangBreakIndent -> max 0 (min (w - 1) (breakIndent w tabstop text))
    wordBreak = woLinebreak opts == WordBreak
    cs = clusters text
    leading =
      if wordBreak
        then sum (map (\c -> clEnd c - clStart c) (takeWhile (isBreakChar . clChar) cs))
        else 0
    lineEnd col = (col `div` w + 1) * w
    atBorder col = col `mod` w == w - 1
    spanFrom column size =
      let
        go end left =
          let
            room = lineEnd end - end
          in
            if left <= room then end + left else go (lineEnd end + hang) (left - room)
      in
        go column size - column
    breakSize vcol size cluster rest =
      let
        adjust = size - 1
        colmax = lineEnd (vcol + adjust) - adjust
        scan prev vcol2 js =
          case js of
            [] -> size
            j : more
              | not (isBreakChar (clChar j) || vcol2 == vcol || not (isBreakChar prev)) -> size
              | otherwise ->
                  let
                    vcol3 = vcol2 + displayWidthAt tabstop vcol2 (clChar j)
                  in
                    if vcol3 >= colmax then colmax - vcol + adjust else scan (clChar j) vcol3 more
      in
        case rest of
          next : _
            | clStart cluster >= leading
            , isBreakChar (clChar cluster)
            , not (isBreakChar (clChar next)) ->
                scan (clChar cluster) vcol rest
          _ -> size
    place vcol0 cluster rest =
      let
        ch = clChar cluster
        hung = if vcol0 > 0 && vcol0 `mod` w == 0 then hang else 0
        vcol = vcol0 + hung
        size0 = displayWidthAt tabstop vcol ch
        fillerWidth =
          if size0 == 2 && Char.ord ch >= 0x80 && atBorder vcol && w > 1 then 1 + hang else 0
        size = if wordBreak then breakSize vcol size0 cluster rest else size0
        shown = vcol + fillerWidth
      in
        Placed
          { plCluster = cluster
          , plGlyph = shown
          , plFiller = if fillerWidth > 0 then 1 else 0
          , plLead = hung + fillerWidth
          , plAfter = shown + spanFrom shown size
          }
    walk acc vcol pending =
      case pending of
        [] -> (reverse acc, vcol)
        c : rest ->
          let
            placed = place vcol c rest
          in
            walk (placed : acc) (plAfter placed) rest
    (placements, finalVcol) = walk [] 0 cs
    arrayOf xs = UArray.listArray (0, len) xs
    perChar f = concatMap (\p -> let n = clEnd (plCluster p) - clStart (plCluster p) in f p n) placements
  in
    LineLayout
      { llWidth = w
      , llLength = len
      , llGlyph = arrayOf (perChar (\p n -> replicate n (plGlyph p)) ++ [finalVcol])
      , llClusterEnd = arrayOf (perChar (\p n -> replicate n (clEnd (plCluster p))) ++ [len])
      , llFiller = arrayOf (perChar (\p n -> plFiller p : replicate (n - 1) 0) ++ [0])
      , llLead = arrayOf (perChar (\p n -> plLead p : replicate (n - 1) 0) ++ [0])
      }

clusterStarts :: LineLayout -> [Int]
clusterStarts layout =
  let
    go at =
      if at >= llLength layout then [] else at : go (llClusterEnd layout ! at)
  in
    go 0

windowColumn :: LineLayout -> Int -> Int
windowColumn layout col =
  let
    len = llLength layout
    c = max 0 col
  in
    if c >= len then llGlyph layout ! len + c - len else llGlyph layout ! c

windowColumnEnd :: LineLayout -> Int -> Int
windowColumnEnd layout col =
  let
    len = llLength layout
    c = max 0 col
    next = llClusterEnd layout ! c
    leadAt = if next < len then llLead layout ! next else 0
  in
    if c >= len then windowColumn layout c else max (llGlyph layout ! c) (llGlyph layout ! next - leadAt - 1)

fillerBefore :: LineLayout -> Int -> Bool
fillerBefore layout at = at >= 0 && at < llLength layout && llFiller layout ! at == 1

windowColumnAt :: LineLayout -> Int -> Int
windowColumnAt layout target =
  let
    len = llLength layout
    reaches at =
      let
        next = llClusterEnd layout ! at
        leadAt = if next < len then llLead layout ! next else 0
      in
        llGlyph layout ! next - leadAt > target
  in
    if target <= 0
      then 0
      else case List.find reaches (clusterStarts layout) of
        Just at -> at
        Nothing -> len

segmentsOf :: LineLayout -> NEL.NonEmpty WrapSeg
segmentsOf layout =
  let
    w = llWidth layout
    len = llLength layout
    cut state at =
      let
        shown = llGlyph layout ! at
      in
        if shown < cutRows state * w
          then state
          else
            let
              closed = if at > cutStart state then [(cutStart state, at)] else []
              skipped = replicate (shown `div` w - cutRows state) (at, at)
            in
              Cut
                { cutRanges = skipped ++ closed ++ cutRanges state
                , cutStart = at
                , cutRows = shown `div` w + 1
                }
    final = List.foldl' cut (Cut [] 0 1) (clusterStarts layout)
    ranges = NEL.reverse ((cutStart final, len) NEL.:| cutRanges final)
    count = NEL.length ranges
    seg row (start, end) =
      WrapSeg
        { wsStart = start
        , wsEnd = end
        , wsScreenRow = row
        , wsLeadCols = if start < end then llGlyph layout ! start - row * w else 0
        , wsStartVcol = if start < end then llGlyph layout ! start else row * w
        , wsIsLast = row == count - 1
        }
  in
    NEL.zipWith seg (0 NEL.:| [1 ..]) ranges

wrapSegments :: LineLayout -> [WrapSeg]
wrapSegments = NEL.toList . segmentsOf

rowScreenHeight :: WrapOpts -> T.Text -> Int
rowScreenHeight opts = NEL.length . segmentsOf . lineLayout opts

screenLineOf :: LineLayout -> Int -> WrapSeg
screenLineOf layout col =
  let
    segs = segmentsOf layout
  in
    case List.find (\s -> col < wsEnd s) segs of
      Just s -> s
      Nothing -> NEL.last segs

screenLineEnd :: LineLayout -> T.Text -> Int -> Int
screenLineEnd layout text col =
  let
    seg = screenLineOf layout col
    end = wsEnd seg
    endsInBlank = case T.unpack (T.take 1 (T.drop (end - 1) text)) of
      [c] -> c == ' ' || c == '\t'
      _ -> False
  in
    if end < llLength layout && end > wsStart seg && endsInBlank then end - 1 else end

cursorScreenPos :: LineLayout -> Int -> (Int, Int)
cursorScreenPos layout col =
  let
    w = llWidth layout
    v = windowColumn layout col
    lastSeg = NEL.last (segmentsOf layout)
    subRow = wsScreenRow lastSeg
    subCol = if v >= (subRow + 1) * w then max 0 (w - 1) else max 0 (v - subRow * w)
  in
    if col < llLength layout then (v `div` w, v `mod` w) else (subRow, subCol)

data RowEnd = LineContinues | LineEnds

data SoftRow = SoftRow
  { srLine :: Int
  , srStart :: Int
  , srText :: T.Text
  , srEnd :: RowEnd
  , srStartVcol :: !Int
  , srLeadCols :: !Int
  }

softRows :: Int -> [T.Text] -> [SoftRow]
softRows width ls = concat (zipWith (lineSoftRows width) [0 ..] ls)

lineSoftRows :: Int -> Int -> T.Text -> [SoftRow]
lineSoftRows width i text =
  let
    row seg =
      SoftRow
        { srLine = i
        , srStart = wsStart seg
        , srText = T.take (wsEnd seg - wsStart seg) (T.drop (wsStart seg) text)
        , srEnd = if wsIsLast seg then LineEnds else LineContinues
        , srStartVcol = wsStartVcol seg
        , srLeadCols = wsLeadCols seg
        }
  in
    map row (wrapSegments (lineLayout (defaultWrapOpts width) text))

cursorSoftRow :: Int -> Int -> [SoftRow] -> (Int, SoftRow)
cursorSoftRow cr cc rows =
  let
    pick found (ix, r) =
      if srLine r == cr && srStart r <= cc then (ix, r) else found
  in
    List.foldl' pick (0, SoftRow cr 0 T.empty LineEnds 0 0) (zip [0 ..] (takeWhile (\r -> srLine r <= cr) rows))

rowsFrom :: Int -> Int -> [T.Text] -> (Int, Int) -> (Int, Int)
rowsFrom width n ls (cr, cc) =
  let
    rows = softRows width ls
    (ix, here) = cursorSoftRow cr cc rows
    target = max 0 (min (length rows - 1) (ix + n))
    lastOffset row =
      case srEnd row of
        LineContinues -> max 0 (T.length (srText row) - 1)
        LineEnds -> T.length (srText row)
  in
    case drop target rows of
      row : _
        | target /= ix ->
            (srLine row, srStart row + min (cc - srStart here) (lastOffset row))
      _ -> (cr, cc)

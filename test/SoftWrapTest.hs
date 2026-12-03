{-# LANGUAGE OverloadedStrings #-}

module SoftWrapTest (run) where

import Data.Char qualified as Char
import Data.List qualified as List
import Data.Text qualified as T
import Graphics.Vty qualified as V
import Remax.Config qualified as Config
import Remax.SoftWrap qualified as SoftWrap
import Remax.Zipper qualified as Z
import Test.QuickCheck qualified as QC

data Case = Case
  { caseOpts :: SoftWrap.WrapOpts
  , caseText :: T.Text
  }
  deriving (Show)

genUnit :: QC.Gen String
genUnit = do
  base <-
    QC.frequency
      [ (8, QC.elements "abcde")
      , (2, pure ' ')
      , (1, pure '\t')
      , (2, QC.elements "-.,/")
      , (2, QC.elements "中日")
      ]
  marks <- QC.frequency [(8, pure 0), (1, QC.choose (1, 2))]
  pure (base : replicate marks '\x301')

genText :: QC.Gen T.Text
genText = do
  indent <- QC.frequency [(2, pure 0), (1, QC.choose (1, 8))]
  units <- QC.sized (\n -> QC.choose (0, n * 2) >>= \k -> QC.vectorOf k genUnit)
  pure (T.pack (replicate indent ' ' ++ concat units))

genOpts :: QC.Gen SoftWrap.WrapOpts
genOpts = do
  width <- QC.choose (1, 24)
  tabstop <- QC.choose (1, 8)
  linebreak <- QC.elements [SoftWrap.HardWrap, SoftWrap.WordBreak]
  indent <- QC.elements [SoftWrap.NoBreakIndent, SoftWrap.HangBreakIndent]
  pure (SoftWrap.WrapOpts width tabstop linebreak indent)

instance QC.Arbitrary Case where
  arbitrary = Case <$> genOpts <*> genText
  shrink (Case o t) =
    map (Case o) (filter (not . startsWithMark) (map T.pack (QC.shrinkList (const []) (T.unpack t))))

newtype Plain = Plain Case
  deriving (Show)

instance QC.Arbitrary Plain where
  arbitrary = do
    o <- genOpts
    indent <- QC.choose (0, 6)
    body <- QC.listOf (QC.frequency [(6, QC.elements "abcdef"), (1, QC.elements "中日")])
    pure (Plain (Case o (T.pack (replicate indent ' ' ++ body))))

layoutOf :: Case -> SoftWrap.LineLayout
layoutOf (Case o t) = SoftWrap.lineLayout o t

segsOf :: Case -> [SoftWrap.WrapSeg]
segsOf = SoftWrap.wrapSegments . layoutOf

widthOf :: Case -> Int
widthOf = SoftWrap.woWidth . caseOpts

startsWithMark :: T.Text -> Bool
startsWithMark t = any isMark (take 1 (T.unpack t))

hangOf :: Case -> Int
hangOf c =
  case SoftWrap.woBreakIndent (caseOpts c) of
    SoftWrap.NoBreakIndent -> 0
    SoftWrap.HangBreakIndent ->
      max 0 (min (widthOf c - 1) (SoftWrap.breakIndent (widthOf c) (SoftWrap.woTabstop (caseOpts c)) (caseText c)))

isMark :: Char -> Bool
isMark c = c /= '\t' && V.safeWcwidth c == 0

refStarts :: T.Text -> [Int]
refStarts t =
  let
    go i cs =
      case cs of
        [] -> []
        _ : rest ->
          let
            n = length (takeWhile isMark rest)
          in
            i : go (i + 1 + n) (drop n rest)
  in
    go 0 (T.unpack t)

startOfCluster :: T.Text -> Int -> Int
startOfCluster t i = last (0 : filter (<= i) (refStarts t))

isWide :: Char -> Bool
isWide c = Char.ord c >= 0x80 && V.safeWcwidth c == 2

ranges :: SoftWrap.LineLayout -> [(Int, Int)]
ranges = map (\s -> (SoftWrap.wsStart s, SoftWrap.wsEnd s)) . SoftWrap.wrapSegments

wordWrap :: Int -> T.Text -> SoftWrap.LineLayout
wordWrap w = SoftWrap.lineLayout (SoftWrap.defaultWrapOpts w)

hardWrap :: Int -> T.Text -> SoftWrap.LineLayout
hardWrap w = SoftWrap.lineLayout ((SoftWrap.defaultWrapOpts w) {SoftWrap.woLinebreak = SoftWrap.HardWrap})

hangWrap :: Int -> T.Text -> SoftWrap.LineLayout
hangWrap w =
  SoftWrap.lineLayout
    ( (SoftWrap.defaultWrapOpts w)
        { SoftWrap.woLinebreak = SoftWrap.HardWrap
        , SoftWrap.woBreakIndent = SoftWrap.HangBreakIndent
        }
    )

leadColsOf :: SoftWrap.LineLayout -> [Int]
leadColsOf = map SoftWrap.wsLeadCols . SoftWrap.wrapSegments

propPartition :: Case -> QC.Property
propPartition c =
  let
    segs = segsOf c
    t = caseText c
    slice s = T.take (SoftWrap.wsEnd s - SoftWrap.wsStart s) (T.drop (SoftWrap.wsStart s) t)
  in
    QC.conjoin
      [ QC.counterexample "has a segment" (not (null segs))
      , map SoftWrap.wsStart (take 1 segs) QC.=== [0]
      , map SoftWrap.wsEnd (take 1 (reverse segs)) QC.=== [T.length t]
      , QC.counterexample "adjacent" (and (zipWith (\a b -> SoftWrap.wsEnd a == SoftWrap.wsStart b) segs (drop 1 segs)))
      , QC.counterexample "ordered" (all (\s -> SoftWrap.wsStart s <= SoftWrap.wsEnd s) segs)
      , T.concat (map slice segs) QC.=== t
      , map SoftWrap.wsScreenRow segs QC.=== [0 .. length segs - 1]
      , map SoftWrap.wsIsLast segs QC.=== (replicate (length segs - 1) False ++ [True])
      , SoftWrap.rowScreenHeight (caseOpts c) t QC.=== length segs
      ]

propSegmentColumns :: Case -> QC.Property
propSegmentColumns c =
  let
    layout = layoutOf c
    w = widthOf c
    check s =
      let
        row = SoftWrap.wsScreenRow s
        start = SoftWrap.wsStart s
      in
        if start < SoftWrap.wsEnd s
          then
            let
              v = SoftWrap.windowColumn layout start
            in
              QC.conjoin
                [ SoftWrap.wsStartVcol s QC.=== v
                , SoftWrap.wsLeadCols s QC.=== v - row * w
                , QC.counterexample "lead within the row" (SoftWrap.wsLeadCols s >= 0 && SoftWrap.wsLeadCols s < w)
                , v `div` w QC.=== row
                ]
          else SoftWrap.wsLeadCols s QC.=== 0 QC..&&. SoftWrap.wsStartVcol s QC.=== row * w
  in
    QC.conjoin (map check (SoftWrap.wrapSegments layout))

propWindowColumnMonotone :: Case -> QC.Property
propWindowColumnMonotone c =
  let
    layout = layoutOf c
    len = T.length (caseText c)
    cols = map (SoftWrap.windowColumn layout) [0 .. len]
    ends = map (SoftWrap.windowColumnEnd layout) [0 .. len - 1]
    starts = refStarts (caseText c)
    clusterEnds = map (SoftWrap.windowColumnEnd layout) starts
    nextCols = map (SoftWrap.windowColumn layout) (drop 1 starts ++ [len])
  in
    QC.conjoin
      [ QC.counterexample "windowColumn nondecreasing" (and (zipWith (<=) cols (drop 1 cols)))
      , SoftWrap.windowColumn layout (len + 3) QC.=== SoftWrap.windowColumn layout len + 3
      , QC.counterexample "end reaches the start" (and (zipWith (<=) cols ends))
      , QC.counterexample "end precedes the next start" (and (zipWith (<) clusterEnds nextCols))
      ]

propWindowColumnAtRoundtrip :: Case -> QC.Property
propWindowColumnAtRoundtrip c =
  let
    layout = layoutOf c
    t = caseText c
    len = T.length t
    check i = SoftWrap.windowColumnAt layout (SoftWrap.windowColumn layout i) QC.=== startOfCluster t i
    targets = [0 .. SoftWrap.windowColumn layout len + 2]
    ats = map (SoftWrap.windowColumnAt layout) targets
  in
    QC.conjoin
      ( QC.counterexample "windowColumnAt nondecreasing" (and (zipWith (<=) ats (drop 1 ats)))
          : QC.counterexample "windowColumnAt bounded" (all (\a -> a >= 0 && a <= len) ats)
          : (SoftWrap.windowColumnAt layout (len * 100 + 100) QC.=== len)
          : map check [0 .. len - 1]
      )

propScreenLineOf :: Case -> QC.Property
propScreenLineOf c =
  let
    layout = layoutOf c
    segs = SoftWrap.wrapSegments layout
    len = T.length (caseText c)
    check col =
      let
        s = SoftWrap.screenLineOf layout col
      in
        QC.conjoin
          [ QC.counterexample "is a segment" (s `elem` segs)
          , QC.counterexample "contains col" (col < 0 || col >= len || (SoftWrap.wsStart s <= col && col < SoftWrap.wsEnd s))
          , QC.counterexample "last past the end" (col < len || SoftWrap.wsIsLast s)
          ]
  in
    QC.conjoin (map check [-3 .. len + 3])

propCursorScreenPos :: Case -> QC.Property
propCursorScreenPos c =
  let
    layout = layoutOf c
    w = widthOf c
    segs = segsOf c
    len = T.length (caseText c)
    check col =
      let
        (r, k) = SoftWrap.cursorScreenPos layout col
        seg = SoftWrap.screenLineOf layout col
      in
        QC.conjoin
          [ QC.counterexample "column in the row" (k >= 0 && k < w)
          , QC.counterexample "row in the line" (r >= 0 && r < length segs)
          , if col < len
              then r QC.=== SoftWrap.wsScreenRow seg
              else r QC.=== length segs - 1
          ]
  in
    QC.conjoin (map check [0 .. len + 3])

propWideNeverSplit :: Case -> QC.Property
propWideNeverSplit c =
  let
    layout = layoutOf c
    w = widthOf c
    t = caseText c
    wideAt i = case T.unpack (T.take 1 (T.drop i t)) of
      [ch] -> isWide ch
      _ -> False
    check i =
      QC.counterexample
        ("wide character at " <> show i <> " straddles a row")
        ((SoftWrap.windowColumn layout i `mod` w) + 2 <= w)
  in
    w > 1 && SoftWrap.woBreakIndent (caseOpts c) == SoftWrap.NoBreakIndent QC.==>
      QC.conjoin (map check (filter wideAt (refStarts t)))

propFillerOnlyBeforeWide :: Case -> QC.Property
propFillerOnlyBeforeWide c =
  let
    layout = layoutOf c
    w = widthOf c
    t = caseText c
    starts = refStarts t
    check i =
      let
        ch = T.index t i
        filled = SoftWrap.fillerBefore layout i
      in
        QC.counterexample
          ("filler at " <> show i)
          ( not filled
              || (isWide ch && SoftWrap.windowColumn layout i `mod` w == hangOf c && w > 1)
          )
  in
    QC.conjoin (map check starts) QC..&&. QC.conjoin (map (\i -> QC.counterexample "mid-cluster filler" (not (SoftWrap.fillerBefore layout i))) (filter (`notElem` starts) [0 .. T.length t - 1]))

propMarksTakeNoRoom :: Case -> QC.Property
propMarksTakeNoRoom c =
  let
    t = caseText c
    bare = T.filter (not . isMark) t
    o = caseOpts c
    withMarks = SoftWrap.lineLayout o t
    without = SoftWrap.lineLayout o bare
  in
    hangOf c == hangOf (Case o bare) QC.==>
      QC.conjoin
        [ SoftWrap.windowColumn withMarks (T.length t) QC.=== SoftWrap.windowColumn without (T.length bare)
        , SoftWrap.rowScreenHeight o t QC.=== SoftWrap.rowScreenHeight o bare
        ]

propBoundariesAtClusters :: Case -> QC.Property
propBoundariesAtClusters c =
  let
    starts = refStarts (caseText c)
    bounds = concatMap (\s -> [SoftWrap.wsStart s, SoftWrap.wsEnd s]) (segsOf c)
  in
    QC.counterexample "boundary inside a cluster" (all (`elem` (T.length (caseText c) : starts)) bounds)

propHangLead :: Case -> QC.Property
propHangLead c =
  let
    o = caseOpts c
    w = widthOf c
    t = caseText c
    hang = max 0 (min (w - 1) (SoftWrap.breakIndent w (SoftWrap.woTabstop o) t))
    later = filter (\s -> SoftWrap.wsScreenRow s > 0 && SoftWrap.wsStart s < SoftWrap.wsEnd s) (segsOf c)
  in
    SoftWrap.woBreakIndent o == SoftWrap.HangBreakIndent QC.==>
      QC.counterexample "hang reached" (all (\s -> SoftWrap.wsLeadCols s >= hang) later)

propBreakIndent :: Case -> QC.Property
propBreakIndent c =
  let
    o = caseOpts c
    w = widthOf c
    t = caseText c
    blanks = T.takeWhile (`elem` (" \t" :: String)) t
    indent = foldl (\col ch -> col + SoftWrap.displayWidthAt (SoftWrap.woTabstop o) col ch) 0 (T.unpack blanks)
    expected = if indent > w - 20 then max 0 (w - 20) else indent
  in
    SoftWrap.breakIndent w (SoftWrap.woTabstop o) t QC.=== expected

propNoBreakCharsAgree :: Plain -> QC.Property
propNoBreakCharsAgree (Plain (Case o t)) =
  let
    hard = SoftWrap.lineLayout o {SoftWrap.woLinebreak = SoftWrap.HardWrap} t
    word = SoftWrap.lineLayout o {SoftWrap.woLinebreak = SoftWrap.WordBreak} t
  in
    ranges hard QC.=== ranges word

propScreenLineEnd :: Case -> QC.Property
propScreenLineEnd c =
  let
    layout = layoutOf c
    t = caseText c
    len = T.length t
    check col =
      let
        s = SoftWrap.screenLineOf layout col
        e = SoftWrap.screenLineEnd layout t col
      in
        QC.counterexample
          ("screenLineEnd " <> show col <> " = " <> show e)
          (e == SoftWrap.wsEnd s || (e == SoftWrap.wsEnd s - 1 && e >= SoftWrap.wsStart s))
  in
    QC.conjoin (map check [0 .. len])

propSoftRows :: Case -> QC.Property
propSoftRows c =
  let
    w = widthOf c
    t = caseText c
    rows = SoftWrap.softRows w [t, "tail"]
    first = filter ((== 0) . SoftWrap.srLine) rows
    second = filter ((== 1) . SoftWrap.srLine) rows
    ends = map (\r -> case SoftWrap.srEnd r of SoftWrap.LineEnds -> True; SoftWrap.LineContinues -> False) first
    starts = map SoftWrap.srStart first
  in
    QC.conjoin
      [ T.concat (map SoftWrap.srText first) QC.=== t
      , ends QC.=== (replicate (length first - 1) False ++ [True])
      , QC.counterexample "row starts" (and (zipWith (<=) starts (drop 1 starts)))
      , T.concat (map SoftWrap.srText second) QC.=== "tail"
      ]

newtype TabText = TabText (Int, Int, T.Text)
  deriving (Show)

instance QC.Arbitrary TabText where
  arbitrary = do
    tabstop <- QC.choose (1, 8)
    vcol <- QC.choose (0, 40)
    text <- genText
    pure (TabText (tabstop, vcol, text))
  shrink (TabText (ts, v, t)) =
    map (\t2 -> TabText (ts, v, t2)) (map T.pack (QC.shrinkList (const []) (T.unpack t)))

propExpandTabsWidth :: TabText -> QC.Property
propExpandTabsWidth (TabText (tabstop, vcol, text)) =
  let
    (expanded, final) = SoftWrap.expandTabsAt tabstop vcol text
  in
    QC.conjoin
      [ V.imageWidth (V.text' V.defAttr expanded) QC.=== final - vcol
      , QC.counterexample "no tabs remain" (T.all (/= '\t') expanded)
      , T.filter (/= ' ') expanded QC.=== T.filter (\c -> c /= ' ' && c /= '\t') text
      ]

propSegmentRendering :: Case -> QC.Property
propSegmentRendering c =
  let
    o = caseOpts c
    w = widthOf c
    t = caseText c
    layout = layoutOf c
    render seg i =
      let
        slice = T.take i (T.drop (SoftWrap.wsStart seg) t)
      in
        V.imageWidth (V.text' V.defAttr (fst (SoftWrap.expandTabsAt (SoftWrap.woTabstop o) (SoftWrap.wsStartVcol seg) slice)))
    overflows i =
      let
        col = SoftWrap.windowColumn layout i
      in
        col `mod` w + SoftWrap.displayWidthAt (SoftWrap.woTabstop o) col (T.index t i) > w
    check seg =
      let
        start = SoftWrap.wsStart seg
        end = SoftWrap.wsEnd seg
        row = SoftWrap.wsScreenRow seg
        width = render seg (end - start)
        placed i =
          QC.counterexample
            ("char " <> show i)
            (SoftWrap.wsLeadCols seg + render seg (i - start) QC.=== SoftWrap.windowColumn layout i - row * w)
        fits =
          QC.counterexample
            ("segment width " <> show width)
            (any overflows [start .. end - 1] || SoftWrap.wsLeadCols seg + width <= w)
      in
        if start < end then QC.conjoin (fits : map placed (filter (`elem` refStarts t) [start .. end - 1])) else QC.property True
  in
    QC.conjoin (map check (SoftWrap.wrapSegments layout))

example :: String -> QC.Property -> (String, QC.Property)
example name prop = (name, QC.once prop)

unitTests :: [(String, QC.Property)]
unitTests =
  [ example "displayWidthAt" $
      QC.conjoin
        [ SoftWrap.displayWidthAt 4 0 '\t' QC.=== 4
        , SoftWrap.displayWidthAt 4 3 '\t' QC.=== 1
        , SoftWrap.displayWidthAt 4 6 '\t' QC.=== 2
        , SoftWrap.displayWidthAt 0 5 '\t' QC.=== 1
        , SoftWrap.displayWidthAt 4 0 'a' QC.=== 1
        , SoftWrap.displayWidthAt 4 0 '中' QC.=== 2
        , SoftWrap.displayWidthAt 4 0 '\x301' QC.=== 0
        ]
  , example "config soft-wrap and screen-lines default off and parse 0/1" $
      let
        def = Config.defaultConfig
        both = Config.parseConfig "soft-wrap = 1\nscreen-lines = 1\n"
        onlyScreen = Config.parseConfig "soft-wrap = 0\nscreen-lines = 1\n"
        bad = Config.parseConfig "soft-wrap = yes\nscreen-lines = nope\n"
      in
        QC.conjoin
          [ Config.cfgSoftWrap def QC.=== False
          , Config.cfgScreenLines def QC.=== False
          , Config.cfgSoftWrap both QC.=== True
          , Config.cfgScreenLines both QC.=== True
          , Config.cfgSoftWrap onlyScreen QC.=== False
          , Config.cfgScreenLines onlyScreen QC.=== True
          , Config.cfgSoftWrap bad QC.=== False
          , Config.cfgScreenLines bad QC.=== False
          ]
  , example "defaultWrapOpts" $
      QC.conjoin
        [ SoftWrap.defaultWrapOpts 0 QC.=== SoftWrap.WrapOpts 1 4 SoftWrap.WordBreak SoftWrap.NoBreakIndent
        , SoftWrap.defaultWrapOpts 30 QC.=== SoftWrap.WrapOpts 30 4 SoftWrap.WordBreak SoftWrap.NoBreakIndent
        ]
  , example "takeDisplayWidth preserves combining marks within column budget" $
      let
        marked = "a\x301\&b\x301\&cdefghij"
      in
        QC.conjoin
          [ SoftWrap.takeDisplayWidth 10 marked QC.=== marked
          , SoftWrap.takeDisplayWidth 2 marked QC.=== "a\x301\&b\x301"
          , SoftWrap.takeDisplayWidth 1 "中a" QC.=== ""
          , SoftWrap.takeDisplayWidth 2 "中a" QC.=== "中"
          , SoftWrap.takeDisplayWidth 0 marked QC.=== ""
          ]
  , example "windowColumnAt handles leading zero-width BOM or mark" $
      QC.conjoin
        [ SoftWrap.windowColumnAt (wordWrap 8 "\xfeff\&ab") 0 QC.=== 0
        , SoftWrap.windowColumnAt (wordWrap 8 "\x301\&a") 0 QC.=== 0
        , SoftWrap.windowColumnAt (wordWrap 8 "\x301") 0 QC.=== 0
        ]
  , example "empty line is one empty segment" $
      QC.conjoin
        [ ranges (wordWrap 5 "") QC.=== [(0, 0)]
        , SoftWrap.rowScreenHeight (SoftWrap.defaultWrapOpts 5) "" QC.=== 1
        , SoftWrap.cursorScreenPos (wordWrap 5 "") 0 QC.=== (0, 0)
        , SoftWrap.windowColumnEnd (wordWrap 5 "\x01") 0 QC.=== 0
        ]
  , example "cursor at end of an exact-width line stays on its last column" $
      let
        exact = wordWrap 5 "abcde"
      in
        QC.conjoin
          [ ranges exact QC.=== [(0, 5)]
          , SoftWrap.cursorScreenPos exact 4 QC.=== (0, 4)
          , SoftWrap.cursorScreenPos exact 5 QC.=== (0, 4)
          , SoftWrap.cursorScreenPos exact 7 QC.=== (0, 4)
          , SoftWrap.cursorScreenPos (wordWrap 5 "abcd") 4 QC.=== (0, 4)
          , SoftWrap.cursorScreenPos (wordWrap 5 "abc") 3 QC.=== (0, 3)
          , ranges (wordWrap 5 "abcdef") QC.=== [(0, 5), (5, 6)]
          , SoftWrap.cursorScreenPos (wordWrap 5 "abcdef") 6 QC.=== (1, 1)
          , SoftWrap.cursorScreenPos (wordWrap 5 "abcdef") 5 QC.=== (1, 0)
          ]
  , example "a wide character at the last column moves to the next row after a filler" $
      let
        l = hardWrap 5 "abcd中x"
        second = SoftWrap.wrapSegments l
      in
        QC.conjoin
          [ ranges l QC.=== [(0, 4), (4, 6)]
          , QC.counterexample "filler" (SoftWrap.fillerBefore l 4)
          , QC.counterexample "no filler elsewhere" (not (any (SoftWrap.fillerBefore l) [0, 1, 2, 3, 5]))
          , SoftWrap.windowColumn l 4 QC.=== 5
          , SoftWrap.windowColumnEnd l 3 QC.=== 3
          , SoftWrap.windowColumnEnd l 4 QC.=== 6
          , SoftWrap.windowColumn l 5 QC.=== 7
          , map SoftWrap.wsLeadCols second QC.=== [0, 0]
          , map SoftWrap.wsStartVcol second QC.=== [0, 5]
          , SoftWrap.cursorScreenPos l 4 QC.=== (1, 0)
          ]
  , example "a wide character that fits is not given a filler" $
      let
        l = hardWrap 5 "ab中c"
      in
        QC.conjoin
          [ ranges l QC.=== [(0, 4)]
          , SoftWrap.windowColumn l 2 QC.=== 2
          , SoftWrap.windowColumn l 3 QC.=== 4
          , QC.counterexample "no filler" (not (SoftWrap.fillerBefore l 2))
          ]
  , example "wide characters at width 1 and 2" $
      QC.conjoin
        [ ranges (hardWrap 1 "中a") QC.=== [(0, 1), (1, 1), (1, 2)]
        , ranges (hardWrap 2 "中中") QC.=== [(0, 1), (1, 2)]
        , QC.counterexample "no filler at width 1" (not (SoftWrap.fillerBefore (hardWrap 1 "a中") 1))
        ]
  , example "combining marks stay with their base at a wrap edge" $
      let
        l = hardWrap 5 "abcde\x301\&f"
      in
        QC.conjoin
          [ ranges l QC.=== [(0, 6), (6, 7)]
          , SoftWrap.windowColumn l 4 QC.=== 4
          , SoftWrap.windowColumn l 5 QC.=== 4
          , SoftWrap.windowColumn l 6 QC.=== 5
          , SoftWrap.windowColumn l 7 QC.=== 6
          , SoftWrap.windowColumnEnd l 4 QC.=== 4
          , SoftWrap.windowColumnEnd l 5 QC.=== 4
          , SoftWrap.windowColumnAt l 4 QC.=== 4
          , SoftWrap.windowColumnAt l 3 QC.=== 3
          , SoftWrap.cursorScreenPos l 5 QC.=== (0, 4)
          ]
  , example "a mark after a base that moved to the next row moves with it" $
      let
        l = hardWrap 4 "abc中\x301z"
      in
        QC.conjoin
          [ ranges l QC.=== [(0, 3), (3, 6)]
          , SoftWrap.windowColumn l 3 QC.=== SoftWrap.windowColumn l 4
          , QC.counterexample "filler" (SoftWrap.fillerBefore l 3)
          , QC.counterexample "none on the mark" (not (SoftWrap.fillerBefore l 4))
          ]
  , example "a tab is as wide as its tab stop" $
      QC.conjoin
        [ SoftWrap.windowColumn (hardWrap 10 "a\tb") 2 QC.=== 4
        , SoftWrap.windowColumn (hardWrap 10 "\tb") 1 QC.=== 4
        , SoftWrap.windowColumn (hardWrap 10 "ab\tb") 3 QC.=== 4
        , SoftWrap.windowColumnEnd (hardWrap 10 "a\tb") 1 QC.=== 3
        ]
  , example "a tab can spill across wrap boundaries" $
      let
        l = SoftWrap.lineLayout (SoftWrap.WrapOpts 4 8 SoftWrap.HardWrap SoftWrap.NoBreakIndent) "ab\tc"
      in
        QC.conjoin
          [ ranges l QC.=== [(0, 3), (3, 3), (3, 4)]
          , SoftWrap.windowColumn l 3 QC.=== 8
          , SoftWrap.windowColumnEnd l 2 QC.=== 7
          , SoftWrap.cursorScreenPos l 3 QC.=== (2, 0)
          , SoftWrap.cursorScreenPos l 2 QC.=== (0, 2)
          , SoftWrap.cursorScreenPos l 4 QC.=== (2, 1)
          , SoftWrap.windowColumnAt l 6 QC.=== 2
          , SoftWrap.windowColumnAt l 8 QC.=== 3
          ]
  , example "a tab that fills a row exactly" $
      QC.conjoin
        [ ranges (SoftWrap.lineLayout (SoftWrap.WrapOpts 8 8 SoftWrap.HardWrap SoftWrap.NoBreakIndent) "\tx") QC.=== [(0, 1), (1, 2)]
        , ranges (SoftWrap.lineLayout (SoftWrap.WrapOpts 8 8 SoftWrap.HardWrap SoftWrap.NoBreakIndent) "\t") QC.=== [(0, 1)]
        ]
  , example "words wrap at break characters" $
      let
        t = "hello world foo"
        word = wordWrap 8 t
      in
        QC.conjoin
          [ ranges word QC.=== [(0, 6), (6, 12), (12, 15)]
          , ranges (hardWrap 8 t) QC.=== [(0, 8), (8, 15)]
          , SoftWrap.windowColumn word 6 QC.=== 8
          , SoftWrap.windowColumn word 5 QC.=== 5
          , SoftWrap.windowColumnEnd word 5 QC.=== 7
          , SoftWrap.windowColumn word 12 QC.=== 16
          , SoftWrap.cursorScreenPos word 6 QC.=== (1, 0)
          ]
  , example "a word longer than the row is split" $
      ranges (wordWrap 4 "abcdefghij") QC.=== [(0, 4), (4, 8), (8, 10)]
  , example "punctuation breaks too" $
      QC.conjoin
        [ ranges (wordWrap 6 "ab-cdefg") QC.=== [(0, 3), (3, 8)]
        , ranges (wordWrap 6 "abcd/efghij") QC.=== [(0, 5), (5, 11)]
        ]
  , example "leading whitespace does not break" $
      QC.conjoin
        [ ranges (wordWrap 4 "   abcdef") QC.=== ranges (hardWrap 4 "   abcdef")
        , ranges (wordWrap 4 "\t abcdef") QC.=== ranges (hardWrap 4 "\t abcdef")
        , ranges (wordWrap 5 "          ") QC.=== ranges (hardWrap 5 "          ")
        ]
  , example "breakIndent clamps to leave twenty columns" $
      QC.conjoin
        [ SoftWrap.breakIndent 30 4 "          x" QC.=== 10
        , SoftWrap.breakIndent 25 4 "          x" QC.=== 5
        , SoftWrap.breakIndent 20 4 "          x" QC.=== 0
        , SoftWrap.breakIndent 10 4 "          x" QC.=== 0
        , SoftWrap.breakIndent 80 4 "\t  x" QC.=== 6
        , SoftWrap.breakIndent 80 4 "x  " QC.=== 0
        , SoftWrap.breakIndent 80 4 "" QC.=== 0
        ]
  , example "hanging indent" $
      let
        t = T.replicate 10 " " <> "abcdefghijklmnopqrstuvwxyzabcdef"
        l = hangWrap 30 t
        shallow = hangWrap 25 t
      in
        QC.conjoin
          [ ranges l QC.=== [(0, 30), (30, 42)]
          , leadColsOf l QC.=== [0, 10]
          , SoftWrap.windowColumn l 30 QC.=== 40
          , SoftWrap.cursorScreenPos l 30 QC.=== (1, 10)
          , leadColsOf shallow QC.=== [0, 5]
          , ranges shallow QC.=== [(0, 25), (25, 42)]
          ]
  , example "hanging indent at width 1 hangs nothing" $
      let
        l = hangWrap 1 "  ab"
      in
        QC.conjoin
          [ ranges l QC.=== [(0, 1), (1, 2), (2, 3), (3, 4)]
          , leadColsOf l QC.=== [0, 0, 0, 0]
          , SoftWrap.cursorScreenPos l 3 QC.=== (3, 0)
          , SoftWrap.cursorScreenPos l 4 QC.=== (3, 0)
          ]
  , example "a hang as wide as the row minus one" $
      let
        l = SoftWrap.lineLayout (SoftWrap.WrapOpts 3 4 SoftWrap.HardWrap SoftWrap.HangBreakIndent) "      abcd"
      in
        QC.counterexample (show (ranges l)) (all (\s -> SoftWrap.wsLeadCols s <= 2) (SoftWrap.wrapSegments l))
  , example "screenLineEnd leaves out the blank a row broke after" $
      let
        t = "hello world foo"
        l = wordWrap 8 t
      in
        QC.conjoin
          [ SoftWrap.screenLineEnd l t 0 QC.=== 5
          , SoftWrap.screenLineEnd l t 5 QC.=== 5
          , SoftWrap.screenLineEnd l t 7 QC.=== 11
          , SoftWrap.screenLineEnd l t 14 QC.=== 15
          , SoftWrap.screenLineEnd l t 15 QC.=== 15
          , SoftWrap.screenLineEnd (hardWrap 8 t) t 0 QC.=== 8
          , SoftWrap.screenLineEnd (hardWrap 4 "ab\tcdef") "ab\tcdef" 0 QC.=== 2
          ]
  , example "expandTabsAt" $
      QC.conjoin
        [ SoftWrap.expandTabsAt 4 0 "a\tb" QC.=== ("a   b", 5)
        , SoftWrap.expandTabsAt 4 3 "\t" QC.=== (" ", 4)
        , SoftWrap.expandTabsAt 0 2 "\t" QC.=== (" ", 3)
        , SoftWrap.expandTabsAt 4 0 "中\t" QC.=== ("中  ", 4)
        , SoftWrap.expandTabsAt 4 7 "" QC.=== ("", 7)
        ]
  , example "softRows and rowsFrom follow display width" $
      QC.conjoin
        [ map SoftWrap.srText (SoftWrap.softRows 8 ["hello world foo"]) QC.=== ["hello ", "world ", "foo"]
        , map SoftWrap.srText (SoftWrap.softRows 5 ["ab中中中"]) QC.=== ["ab中", "中中"]
        , map SoftWrap.srStart (SoftWrap.softRows 8 ["hello world foo"]) QC.=== [0, 6, 12]
        , SoftWrap.rowsFrom 8 1 ["hello world foo"] (0, 2) QC.=== (0, 8)
        , SoftWrap.rowsFrom 8 (-1) ["hello world foo"] (0, 8) QC.=== (0, 2)
        , SoftWrap.rowsFrom 8 1 ["ab", "cd"] (0, 1) QC.=== (1, 1)
        , SoftWrap.rowsFrom 8 5 ["ab", "cd"] (0, 1) QC.=== (1, 1)
        ]
  ]

data ZOp
  = ZMove Int Int
  | ZStep Int Int
  | ZUp
  | ZDown
  | ZLeft
  | ZRight
  | ZHome
  | ZEnd
  | ZInsert Char
  | ZBreak
  | ZDelete
  | ZBackspace
  deriving (Show)

instance QC.Arbitrary ZOp where
  arbitrary =
    QC.frequency
      [ (3, ZMove <$> QC.choose (-3, 12) <*> QC.choose (-3, 12))
      , (3, ZStep <$> QC.choose (-6, 6) <*> QC.choose (-3, 12))
      , (2, pure ZUp)
      , (2, pure ZDown)
      , (1, pure ZLeft)
      , (1, pure ZRight)
      , (1, pure ZHome)
      , (1, pure ZEnd)
      , (3, ZInsert <$> QC.elements "abc ")
      , (2, pure ZBreak)
      , (1, pure ZDelete)
      , (1, pure ZBackspace)
      ]

applyOp :: ZOp -> Z.TextZipper T.Text -> Z.TextZipper T.Text
applyOp op z =
  case op of
    ZMove r c -> Z.moveCursor (r, c) z
    ZStep d c -> Z.stepLines d c z
    ZUp -> Z.moveUp z
    ZDown -> Z.moveDown z
    ZLeft -> Z.moveLeft z
    ZRight -> Z.moveRight z
    ZHome -> Z.gotoBOL z
    ZEnd -> Z.gotoEOL z
    ZInsert ch -> Z.insertChar ch z
    ZBreak -> Z.breakLine z
    ZDelete -> Z.deleteChar z
    ZBackspace -> Z.deletePrevChar z

shrinkLines :: [T.Text] -> [[T.Text]]
shrinkLines = QC.shrinkList (map T.pack . QC.shrink . T.unpack)

genLines :: QC.Gen [T.Text]
genLines = QC.listOf (T.pack <$> QC.listOf (QC.elements "ab c"))

buildZipper :: [T.Text] -> [ZOp] -> Z.TextZipper T.Text
buildZipper ls ops = List.foldl' (flip applyOp) (Z.textZipper ls Nothing) ops

modelMove :: (Int, Int) -> Z.TextZipper T.Text -> ([T.Text], (Int, Int))
modelMove (row, col) z =
  let
    ls = Z.getText z
    r = max 0 (min row (length ls - 1))
    line = T.concat (take 1 (drop r ls))
  in
    (ls, (r, max 0 (min col (T.length line))))

agreesWithModel :: ([T.Text], (Int, Int)) -> Z.TextZipper T.Text -> QC.Property
agreesWithModel (ls, (r, c)) z =
  QC.conjoin
    [ Z.getText z QC.=== ls
    , Z.cursorPosition z QC.=== (r, c)
    , Z.lineCount z QC.=== length ls
    , Z.linesAbove z QC.=== reverse (take r ls)
    , Z.linesBelow z QC.=== drop (r + 1) ls
    , Z.currentLine z QC.=== T.concat (take 1 (drop r ls))
    , take 1 (Z.linesUpward z) QC.=== [T.concat (take 1 (drop r ls))]
    ]

propMoveCursorModel :: QC.Property
propMoveCursorModel =
  QC.forAllShrink genLines shrinkLines $ \ls ->
    QC.forAllShrink (QC.listOf QC.arbitrary) QC.shrink $ \ops ->
      QC.forAll ((,) <$> QC.choose (-4, 14) <*> QC.choose (-4, 14)) $ \target ->
        let
          z = buildZipper ls ops
        in
          agreesWithModel (modelMove target z) (Z.moveCursor target z)

propStepLinesModel :: QC.Property
propStepLinesModel =
  QC.forAllShrink genLines shrinkLines $ \ls ->
    QC.forAllShrink (QC.listOf QC.arbitrary) QC.shrink $ \ops ->
      QC.forAll ((,) <$> QC.choose (-14, 14) <*> QC.choose (-4, 14)) $ \(delta, col) ->
        let
          z = buildZipper ls ops
          (r0, _) = Z.cursorPosition z
        in
          agreesWithModel (modelMove (r0 + delta, col) z) (Z.stepLines delta col z)

propMoveCursorFixesPosition :: QC.Property
propMoveCursorFixesPosition =
  QC.forAllShrink genLines shrinkLines $ \ls ->
    QC.forAllShrink (QC.listOf QC.arbitrary) QC.shrink $ \ops ->
      let
        z = buildZipper ls ops
        moved = Z.moveCursor (Z.cursorPosition z) z
      in
        agreesWithModel (Z.getText z, Z.cursorPosition z) moved

exampleStepLines :: [(String, QC.Property)]
exampleStepLines =
  let
    z = Z.textZipper ["one", "two", "three", "four"] Nothing
    at p = Z.cursorPosition (Z.moveCursor p z)
  in
    [ example "stepLines on the examples" $
        QC.conjoin
          [ Z.cursorPosition (Z.stepLines 2 2 z) QC.=== (2, 2)
          , Z.cursorPosition (Z.stepLines 99 99 z) QC.=== (3, 4)
          , Z.cursorPosition (Z.stepLines (-5) (-5) (Z.stepLines 3 0 z)) QC.=== (0, 0)
          , Z.linesAbove (Z.stepLines 2 0 z) QC.=== ["two", "one"]
          , Z.linesBelow (Z.stepLines 2 0 z) QC.=== ["four"]
          , Z.linesBelow (Z.stepLines (-1) 0 (Z.stepLines 3 0 z)) QC.=== ["four"]
          , at (1, 1) QC.=== (1, 1)
          , Z.cursorPosition (Z.stepLines 3 1 (Z.textZipper [] Nothing)) QC.=== (0, 0)
          , Z.getText (Z.stepLines 2 1 z) QC.=== ["one", "two", "three", "four"]
          ]
    ]

tests :: [(String, QC.Property)]
tests =
  unitTests
    ++ exampleStepLines
    ++ [ ("segments partition the line", QC.property propPartition)
       , ("segment columns and screen rows agree", QC.property propSegmentColumns)
       , ("windowColumn is monotone", QC.property propWindowColumnMonotone)
       , ("windowColumnAt inverts windowColumn", QC.property propWindowColumnAtRoundtrip)
       , ("screenLineOf is total", QC.property propScreenLineOf)
       , ("cursorScreenPos stays in the row", QC.property propCursorScreenPos)
       , ("wide characters never straddle a row", QC.property propWideNeverSplit)
       , ("fillers precede only wide characters", QC.property propFillerOnlyBeforeWide)
       , ("combining marks take no room", QC.property propMarksTakeNoRoom)
       , ("segments break between clusters", QC.property propBoundariesAtClusters)
       , ("hung rows start at the hang", QC.property propHangLead)
       , ("breakIndent matches its definition", QC.property propBreakIndent)
       , ("text without break characters wraps the same either way", QC.property propNoBreakCharsAgree)
       , ("screenLineEnd is the end or one before", QC.property propScreenLineEnd)
       , ("softRows rebuild the line", QC.property propSoftRows)
       , ("expanded tabs render as wide as the columns they cover", QC.property propExpandTabsWidth)
       , ("a segment renders where the layout put it", QC.property propSegmentRendering)
       , ("moveCursor agrees with the getText model", propMoveCursorModel)
       , ("stepLines agrees with the getText model", propStepLinesModel)
       , ("moveCursor to the cursor changes nothing", propMoveCursorFixesPosition)
       ]

runOne :: (String, QC.Property) -> IO Bool
runOne (name, prop) = do
  result <- QC.quickCheckWithResult QC.stdArgs {QC.maxSuccess = 300, QC.chatty = False} prop
  case result of
    QC.Success {} -> pure True
    _ -> do
      putStrLn ("FAILED: " <> name)
      putStrLn (QC.output result)
      pure False

run :: IO Bool
run = do
  results <- mapM runOne tests
  putStrLn (show (length (filter id results)) ++ "/" ++ show (length results) ++ " soft wrap checks passed")
  pure (and results)

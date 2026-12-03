{-# LANGUAGE OverloadedStrings #-}

module ScreenLinesTest (run) where

import Data.Char qualified as Char
import Data.List qualified as List
import Data.Maybe qualified as Maybe
import Data.Text qualified as T
import Graphics.Vty qualified as V
import Remax.Emacs qualified as Emacs
import Remax.Modal qualified as Modal
import Remax.SoftWrap qualified as SoftWrap
import Remax.Vi qualified as Vi
import Remax.Zipper qualified as Z
import Test.QuickCheck qualified as QC

data Flavor = FlavorVi | FlavorHelix | FlavorEmacs
  deriving (Eq, Show)

data Session = Session
  { sessEd :: Modal.EdState
  , sessKeys :: Vi.ViKeys
  }

startSession :: SoftWrap.RowLayout -> [T.Text] -> Session
startSession layout ls =
  Session
    { sessEd = (Modal.newEdState 0 ls) {Modal.edRowLayout = layout}
    , sessKeys = Vi.viIdle
    }

press :: Flavor -> Session -> V.Event -> Session
press flavor s ev =
  let
    ed = sessEd s
    typing =
      case Modal.handleInsert ev ed of
        Modal.InsertHandled next -> s {sessEd = next}
        Modal.InsertExit next -> s {sessEd = next}
        Modal.InsertUnhandled -> s
    inInsert = Modal.edMode ed == Modal.Insert
    replaced = maybe s (\next -> s {sessEd = next})
  in
    case flavor of
      FlavorVi
        | inInsert -> typing
        | otherwise ->
            case Vi.handleVi (sessKeys s) ev ed of
              Vi.ViPending k -> s {sessKeys = k}
              Vi.ViDone k next -> Session next k
              Vi.ViUnhandled -> s
      FlavorHelix
        | inInsert -> typing
        | otherwise -> replaced (Modal.handleNormal ev ed)
      FlavorEmacs -> replaced (Emacs.handleEmacs ev ed)

namedKey :: String -> V.Event
namedKey name =
  case name of
    "Esc" -> V.EvKey V.KEsc []
    "Down" -> V.EvKey V.KDown []
    "Up" -> V.EvKey V.KUp []
    "Left" -> V.EvKey V.KLeft []
    "Right" -> V.EvKey V.KRight []
    "Home" -> V.EvKey V.KHome []
    "End" -> V.EvKey V.KEnd []
    "BS" -> V.EvKey V.KBS []
    "CR" -> V.EvKey V.KEnter []
    ['C', '-', c] -> V.EvKey (V.KChar c) [V.MCtrl]
    ['M', '-', c] -> V.EvKey (V.KChar c) [V.MMeta]
    _ -> V.EvKey V.KEsc []

keyEvents :: String -> [V.Event]
keyEvents keys =
  case keys of
    [] -> []
    '<' : rest ->
      case break (== '>') rest of
        (name, '>' : more) -> namedKey name : keyEvents more
        _ -> V.EvKey (V.KChar '<') [] : keyEvents rest
    c : rest -> V.EvKey (V.KChar c) [] : keyEvents rest

type Keys = String

playFrom :: Flavor -> Session -> Keys -> Session
playFrom flavor s keys = List.foldl' (press flavor) s (keyEvents keys)

play :: Flavor -> SoftWrap.RowLayout -> [T.Text] -> Keys -> Session
play flavor layout ls = playFrom flavor (startSession layout ls)

bufferOf :: Session -> [T.Text]
bufferOf = Modal.bufferLines . sessEd

cursorOf :: Session -> (Int, Int)
cursorOf = Modal.cursorRC . sessEd

screenOn :: Int -> SoftWrap.RowLayout
screenOn width = SoftWrap.WrappedRows (SoftWrap.defaultWrapOpts width) SoftWrap.ScreenLineOn

screenOff :: Int -> SoftWrap.RowLayout
screenOff width = SoftWrap.WrappedRows (SoftWrap.defaultWrapOpts width) SoftWrap.ScreenLineOff

wrappedLines :: [T.Text]
wrappedLines = ["aaaa bbbb cccc dddd eeee ffff", "gggg"]

data Check
  = Buffer [T.Text]
  | Cursor (Int, Int)
  | Kill T.Text
  | Want (Maybe Modal.WantCol)
  | LineRows (Maybe (Int, Int))
  | ModeIs Modal.Mode

verify :: Session -> Check -> QC.Property
verify s check =
  let
    ed = sessEd s
  in
    case check of
      Buffer ls -> bufferOf s QC.=== ls
      Cursor pos -> cursorOf s QC.=== pos
      Kill k -> Modal.edKill ed QC.=== k
      Want w -> Modal.edWantCol ed QC.=== w
      LineRows rows -> Modal.selectionRows ed QC.=== rows
      ModeIs m -> Modal.edMode ed QC.=== m

scenario ::
  String ->
  Flavor ->
  SoftWrap.RowLayout ->
  [T.Text] ->
  Keys ->
  [Check] ->
  (String, QC.Property)
scenario name flavor layout ls keys checks =
  let
    s = play flavor layout ls keys
  in
    (name <> " [" <> keys <> "]", QC.once (QC.conjoin (map (verify s) checks)))

on :: Flavor -> String -> [T.Text] -> Keys -> [Check] -> (String, QC.Property)
on flavor name = scenario name flavor (screenOn 20)

off :: Flavor -> String -> [T.Text] -> Keys -> [Check] -> (String, QC.Property)
off flavor name = scenario name flavor (screenOff 20)

plainRows :: Flavor -> String -> [T.Text] -> Keys -> [Check] -> (String, QC.Property)
plainRows flavor name = scenario name flavor SoftWrap.LineRows

viOn :: String -> Keys -> [Check] -> (String, QC.Property)
viOn name keys = on FlavorVi name wrappedLines keys

viOff :: String -> Keys -> [Check] -> (String, QC.Property)
viOff name keys = off FlavorVi name wrappedLines keys

viScenarios :: [(String, QC.Property)]
viScenarios =
  [ viOn "j moves by screen lines" "wj" [Cursor (0, 25)]
  , viOn "j on the last screen line crosses to the next row" "wjj" [Cursor (1, 3)]
  , viOn "k goes back up a screen line" "wjjk" [Cursor (0, 25)]
  , viOn "gj moves by buffer lines" "wjjgj" [Cursor (1, 3)]
  , viOn "gk moves by buffer lines" "wjjgjgk" [Cursor (0, 5)]
  , viOn "gj then gk from wrapped screen line returns to column 25" "wjjkgjgk" [Cursor (0, 25)]
  , viOn "gj from the first row" "gj" [Cursor (1, 0)]
  , viOn "2j counts screen lines" "w2j" [Cursor (1, 3)]
  , viOn "down arrow moves by screen lines" "<Down>" [Cursor (0, 20)]
  , viOn "0 goes to the start of the screen line" "jl0" [Cursor (0, 20)]
  , viOn "$ goes to the end of the screen line" "jl0$" [Cursor (0, 28)]
  , viOn "g0 goes to the start of the buffer line" "jl0$g0" [Cursor (0, 0)]
  , viOn "$ on the first screen line stops on the blank before the break" "jl0$g0$" [Cursor (0, 19)]
  , viOn "$ then j keeps the end of line" "jl0$g0$j" [Cursor (0, 28), Want (Just Modal.WantEnd)]
  , viOn "g$ goes to the end of the buffer line" "g$" [Cursor (0, 28), Want (Just Modal.WantEnd)]
  , viOn "^ stays within the screen line" "j^" [Cursor (0, 20)]
  , viOn "g^ goes to the first non-blank of the buffer line" "jg^" [Cursor (0, 0)]
  , viOn "2$ ends the next screen line" "2$" [Cursor (0, 28)]
  , viOn "gm goes half a screen width along" "gm" [Cursor (0, 10)]
  , viOn "gm on the last screen line stops at the last character" "jgm" [Cursor (0, 28)]
  , viOn "a wanted column survives j and is dropped by h" "wj" [Want (Just (Modal.WantCol 25))]
  , viOn "h clears the wanted column" "wjh" [Want Nothing]
  , viOn "x clears the wanted column" "wjx" [Want Nothing]
  , viOn "dd on the last screen line keeps the line break" "jdd" [Buffer ["aaaa bbbb cccc dddd ", "gggg"], Kill "eeee ffff\n"]
  , viOn "dd on the first screen line deletes only it" "dd" [Buffer ["eeee ffff", "gggg"], Kill "aaaa bbbb cccc dddd \n"]
  , viOn "2dd over every screen line deletes the row" "2dd" [Buffer ["gggg"], Kill "aaaa bbbb cccc dddd eeee ffff\n"]
  , viOn "dj over every screen line deletes the row" "dj" [Buffer ["gggg"]]
  , viOn "jdj deletes to the end of the next screen line" "jdj" [Buffer ["aaaa bbbb cccc dddd "], Kill "eeee ffff\ngggg\n"]
  , viOn "dk from a later screen line takes the whole row" "jdk" [Buffer ["gggg"]]
  , viOn "yyp puts the screen line below" "jyyp" [Buffer ["aaaa bbbb cccc dddd eeee ffff", "eeee ffff", "gggg"]]
  , viOn "yy leaves the cursor at the start of the screen line" "jlyy" [Cursor (0, 20), Kill "eeee ffff\n"]
  , viOn "cc changes a screen line without splitting the row" "jccX<Esc>" [Buffer ["aaaa bbbb cccc dddd X", "gggg"]]
  , viOn "cc on the first screen line" "ccX<Esc>" [Buffer ["Xeeee ffff", "gggg"]]
  , viOn "D deletes to the end of the screen line" "wD" [Buffer ["aaaa eeee ffff", "gggg"]]
  , viOn "C changes to the end of the screen line" "wCx<Esc>" [Buffer ["aaaa xeeee ffff", "gggg"]]
  , viOn "D on the last screen line" "jwD" [Buffer ["aaaa bbbb cccc dddd eeee ", "gggg"]]
  , viOn "u after dd puts back the screen line" "jddu" [Buffer wrappedLines]
  , viOn "gUU upper-cases the screen line" "gUU" [Buffer ["AAAA BBBB CCCC DDDD eeee ffff", "gggg"]]
  , viOn "Y yanks the screen line" "jY" [Kill "eeee ffff\n"]
  , viOn ">> indents the whole buffer line" ">>" [Buffer ["  aaaa bbbb cccc dddd eeee ffff", "gggg"]]
  , viOn "<< unindents the whole buffer line" ">>j<<" [Buffer ["aaaa bbbb cccc dddd eeee ffff", "gggg"]]
  , viOn "V selects the screen line and d deletes its text" "jVd" [Buffer ["aaaa bbbb cccc dddd ", "gggg"]]
  , viOn "V over every screen line deletes the row" "Vjd" [Buffer ["gggg"]]
  , viOn "V from a later screen line to the next row" "jVjd" [Buffer ["aaaa bbbb cccc dddd "], Kill "eeee ffff\ngggg\n"]
  , viOn "V reports the buffer rows it covers" "Vj" [LineRows (Just (0, 0))]
  , viOn "V reports rows across buffer lines" "Vjj" [LineRows (Just (0, 1))]
  , viOn "Vc changes the screen line" "jVcX<Esc>" [Buffer ["aaaa bbbb cccc dddd X", "gggg"]]
  , viOn "Vy over a screen line yanks it as a line" "jVy" [Kill "eeee ffff\n", Cursor (0, 20)]
  , viOn "Vjy yanks the whole row" "Vjy" [Kill "aaaa bbbb cccc dddd eeee ffff\n"]
  , viOn "Esc clears a screen-line selection" "jV<Esc>" [LineRows Nothing]
  , viOn "I starts at the screen line start" "jIx<Esc>" [Buffer ["aaaa bbbb cccc dddd xeeee ffff", "gggg"]]
  , viOn "A stops before the break blank" "Ax<Esc>" [Buffer ["aaaa bbbb cccc ddddx eeee ffff", "gggg"]]
  , viOn "A on the last screen line appends at the end" "jAx<Esc>" [Buffer ["aaaa bbbb cccc dddd eeee ffffx", "gggg"]]
  , viOn "Down in insert moves a screen line" "wi<Down>" [Cursor (0, 25), ModeIs Modal.Insert]
  , viOn "Down again crosses to the next row" "wi<Down><Down>" [Cursor (1, 4)]
  , viOn "Up goes back with the wanted column" "wi<Down><Down><Up>" [Cursor (0, 25)]
  , viOn "Up again reaches the first screen line" "wi<Down><Down><Up><Up>" [Cursor (0, 5)]
  , viOn "typing after the moves lands at the column" "wi<Down><Down><Up><Up>x<Esc>" [Buffer ["aaaa xbbbb cccc dddd eeee ffff", "gggg"]]
  , viOn "Esc at the start of a screen line leaves the cursor there" "jIx<BS><Esc>" [Cursor (0, 20)]
  , viOn "f looks on the screen line only" "fe" [Cursor (0, 0)]
  , viOn "F looks on the screen line only" "jFa" [Cursor (0, 20)]
  , viOn "f finds within the second screen line" "jFaff" [Cursor (0, 25)]
  , viOn "f finds within the first screen line" "fd" [Cursor (0, 15)]
  , viOn "; repeats within the screen line" "jfe;" [Cursor (0, 22)]
  , viOn ", reverses within the screen line" "jfe;," [Cursor (0, 21)]
  , viOn "t stops before the target" "jtf" [Cursor (0, 24)]
  , viOff "j stays on buffer lines" "wj" [Cursor (1, 3)]
  , viOff "$ goes to the end of the buffer line" "$" [Cursor (0, 28)]
  , viOff "gj moves by screen lines" "wgj" [Cursor (0, 25)]
  , viOff "gk moves back by screen lines" "wgjgk" [Cursor (0, 5)]
  , viOff "g0 goes to the screen line start" "gjlg0" [Cursor (0, 20)]
  , viOff "g$ goes to the screen line end" "g$" [Cursor (0, 19), Want (Just Modal.WantEnd)]
  , viOff "g^ goes to the screen line first non-blank" "gjlg^" [Cursor (0, 20)]
  , viOff "gm goes half a screen width along" "gm" [Cursor (0, 10)]
  , viOff "dd deletes the whole row" "jdd" [Buffer ["aaaa bbbb cccc dddd eeee ffff"]]
  , viOff "dd on the first row" "dd" [Buffer ["gggg"]]
  , viOff "f finds across the whole buffer line" "fe" [Cursor (0, 20)]
  , viOff "$ then j keeps the end of line" "$j" [Cursor (1, 3)]
  , plainRows FlavorVi "gj is j without wrapping" wrappedLines "gj" [Cursor (1, 0)]
  , plainRows FlavorVi "g$ is $ without wrapping" wrappedLines "g$" [Cursor (0, 28)]
  , plainRows FlavorVi "gm does nothing without wrapping" wrappedLines "gm" [Cursor (0, 0)]
  , on FlavorVi "D on an empty line keeps the next line" ["", "x"] "D" [Buffer ["", "x"]]
  , on FlavorVi "C on an empty line keeps the next line" ["", "x"] "Cy<Esc>" [Buffer ["y", "x"]]
  , on FlavorVi "delete the last line" ["  abc", "  def", "  ghi"] "GVd" [Buffer ["  abc", "  def"]]
  , scenario "empty overflow segment from multi-row tab never traps k" FlavorVi (SoftWrap.WrappedRows (SoftWrap.WrapOpts 2 4 SoftWrap.HardWrap SoftWrap.NoBreakIndent) SoftWrap.ScreenLineOn) ["\tx"] "lk" [Cursor (0, 0)]
  , scenario "empty overflow segment from wide char at width 1 never traps k" FlavorVi (SoftWrap.WrappedRows (SoftWrap.WrapOpts 1 4 SoftWrap.HardWrap SoftWrap.NoBreakIndent) SoftWrap.ScreenLineOn) ["中a"] "lk" [Cursor (0, 0)]
  , helixOn "replace clears stale WantCol" "glra" [Want Nothing]
  , helixOn "selectRun miw clears stale WantCol" "glmiw" [Want Nothing]
  , on FlavorHelix "selectPair mi( clears stale WantCol" ["(abc)"] "glhmi(" [Want Nothing]
  , on FlavorVi "then dd the next" ["  abc", "  def", "  ghi"] "GVddd" [Buffer ["  abc"]]
  , on FlavorVi "delete with a line motion" ["  abc", "  def", "  ghi", "  jkl"] "dj" [Buffer ["  ghi", "  jkl"]]
  , on FlavorVi "dk after dj empties the buffer" ["  abc", "  def", "  ghi", "  jkl"] "djjdk" [Buffer [""]]
  ]

helixOn :: String -> Keys -> [Check] -> (String, QC.Property)
helixOn name keys = on FlavorHelix name wrappedLines keys

helixOff :: String -> Keys -> [Check] -> (String, QC.Property)
helixOff name keys = off FlavorHelix name wrappedLines keys

helixScenarios :: [(String, QC.Property)]
helixScenarios =
  [ helixOn "j moves by screen lines" "j" [Cursor (0, 20), Want (Just (Modal.WantCol 20))]
  , helixOn "j twice reaches the next row" "jj" [Cursor (1, 0)]
  , helixOn "k goes back up a screen line" "jjk" [Cursor (0, 20)]
  , helixOn "k to the first screen line" "jjkk" [Cursor (0, 0)]
  , helixOn "j keeps the column across screen lines" "wjj" [Cursor (1, 4)]
  , helixOn "gj moves by buffer lines" "gj" [Cursor (1, 0)]
  , helixOn "gk moves by buffer lines" "jjgk" [Cursor (0, 0)]
  , helixOn "Down in insert moves a screen line" "i<Down>" [Cursor (0, 20)]
  , helixOn "gh goes to the screen line start" "jlgh" [Cursor (0, 20)]
  , helixOn "gl goes to the screen line end" "gl" [Cursor (0, 19), Want (Just Modal.WantEnd)]
  , helixOn "gl on the last screen line goes past the last character" "jgl" [Cursor (0, 29)]
  , helixOn "gl then j keeps the end" "gljj" [Cursor (1, 4)]
  , on FlavorHelix "gs goes to the first non-blank" ["    abc", "def"] "gs" [Cursor (0, 4)]
  , helixOn "Home is gh" "jl<Home>" [Cursor (0, 20)]
  , helixOn "End is gl" "<End>" [Cursor (0, 19)]
  , helixOn "x selects the screen line" "x" [LineRows (Just (0, 0))]
  , helixOn "xd deletes the first screen line" "xd" [Buffer ["eeee ffff", "gggg"]]
  , helixOn "xxd extends over the second screen line" "xxd" [Buffer ["gggg"]]
  , helixOn "jxd deletes the last screen line" "jxd" [Buffer ["aaaa bbbb cccc dddd ", "gggg"]]
  , helixOn "xy yanks the screen line as a line" "xy" [Kill "aaaa bbbb cccc dddd \n"]
  , helixOn "xxy yanks the row" "xxy" [Kill "aaaa bbbb cccc dddd eeee ffff\n"]
  , helixOn "xxxy extends into the next row" "xxxy" [Kill "aaaa bbbb cccc dddd eeee ffff\ngggg\n"]
  , helixOn "xc changes the screen line" "xcZ<Esc>" [Buffer ["Zeeee ffff", "gggg"]]
  , helixOn "x~ flips the case of the screen line" "x~" [Buffer ["AAAA BBBB CCCC DDDD eeee ffff", "gggg"]]
  , helixOn "xr replaces the characters of the screen line" "xr-" [Buffer ["--------------------eeee ffff", "gggg"]]
  , helixOn "xx then r replaces the whole row" "xxr-" [Buffer ["-----------------------------", "gggg"]]
  , helixOn "x then p pastes the yanked screen line below" "xyp" [Buffer ["aaaa bbbb cccc dddd eeee ffff", "aaaa bbbb cccc dddd ", "gggg"]]
  , helixOn "I inserts at the screen line start" "jIx<Esc>" [Buffer ["aaaa bbbb cccc dddd xeeee ffff", "gggg"]]
  , helixOn "A appends before the break blank" "Ax<Esc>" [Buffer ["aaaa bbbb cccc ddddx eeee ffff", "gggg"]]
  , helixOn "A on the last screen line" "jAx<Esc>" [Buffer ["aaaa bbbb cccc dddd eeee ffffx", "gggg"]]
  , helixOn "f looks on the screen line only" "fe" [Cursor (0, 0)]
  , helixOn "f finds within the screen line" "fd" [Cursor (0, 15)]
  , helixOn "F looks on the screen line only" "jFa" [Cursor (0, 20)]
  , helixOn "t stops before the target" "jtf" [Cursor (0, 24)]
  , helixOn "T stops after the target" "jlllllllllTe" [Cursor (0, 24)]
  , helixOff "j moves by buffer lines" "j" [Cursor (1, 0)]
  , helixOff "j keeps the column" "wj" [Cursor (1, 4)]
  , helixOff "gj moves by screen lines" "gj" [Cursor (0, 20)]
  , helixOff "gk moves back by screen lines" "gjgk" [Cursor (0, 0)]
  , helixOff "gh goes to the buffer line start" "gjlgh" [Cursor (0, 0)]
  , helixOff "gl goes to the buffer line end" "gl" [Cursor (0, 29), Want (Just Modal.WantEnd)]
  , helixOff "x selects whole lines" "xd" [Buffer ["gggg"]]
  , helixOff "f finds across the buffer line" "fe" [Cursor (0, 20)]
  , plainRows FlavorHelix "gj is j without wrapping" wrappedLines "gj" [Cursor (1, 0)]
  , plainRows FlavorHelix "j keeps the column" wrappedLines "wj" [Cursor (1, 4)]
  , plainRows FlavorHelix "j then k restores a long column" ["abcdef", "ab", "abcdef"] "lllllljjkk" [Cursor (0, 6)]
  ]

emacsOn :: String -> Keys -> [Check] -> (String, QC.Property)
emacsOn name keys = on FlavorEmacs name wrappedLines keys

emacsOff :: String -> Keys -> [Check] -> (String, QC.Property)
emacsOff name keys = off FlavorEmacs name wrappedLines keys

emacsScenarios :: [(String, QC.Property)]
emacsScenarios =
  [ emacsOn "C-n moves by screen lines" "<C-n>" [Cursor (0, 20), Want (Just (Modal.WantCol 20))]
  , emacsOn "C-n twice reaches the next row" "<C-n><C-n>" [Cursor (1, 0)]
  , emacsOn "C-p goes back up" "<C-n><C-n><C-p>" [Cursor (0, 20)]
  , emacsOn "Down is C-n" "<Down>" [Cursor (0, 20)]
  , emacsOn "Up is C-p" "<Down><Up>" [Cursor (0, 0)]
  , emacsOn "C-n keeps the column across screen lines" "<C-f><C-f><C-f><C-f><C-f><C-n><C-n>" [Cursor (1, 4)]
  , emacsOn "C-a goes to the screen line start" "<C-n><C-f><C-a>" [Cursor (0, 20)]
  , emacsOn "C-e goes to the screen line end" "<C-e>" [Cursor (0, 19), Want (Just Modal.WantEnd)]
  , emacsOn "C-e on the last screen line goes to the line end" "<C-n><C-e>" [Cursor (0, 29)]
  , emacsOn "C-e then C-n keeps the end" "<C-e><C-n>" [Cursor (0, 29)]
  , emacsOn "C-k kills to the end of the screen line without the newline" "<C-k>" [Buffer ["eeee ffff", "gggg"], Kill "aaaa bbbb cccc dddd "]
  , emacsOn "C-k on the last screen line kills the rest of the row" "<C-n><C-k>" [Buffer ["aaaa bbbb cccc dddd ", "gggg"], Kill "eeee ffff"]
  , emacsOn "C-k at the end of the row kills the newline" "<C-n><C-k><C-k>" [Buffer ["aaaa bbbb cccc dddd gggg"], Kill "\n"]
  , emacsOn "C-k mid screen line" "<C-f><C-f><C-k>" [Buffer ["aaeeee ffff", "gggg"], Kill "aa bbbb cccc dddd "]
  , emacsOn "C-k keeps the mark" "<C-@><C-n><C-k>" [Buffer ["aaaa bbbb cccc dddd ", "gggg"], Cursor (0, 20)]
  , emacsOff "C-n moves by buffer lines" "<C-n>" [Cursor (1, 0)]
  , emacsOff "C-n keeps the column" "<C-f><C-f><C-f><C-f><C-f><C-n>" [Cursor (1, 4)]
  , emacsOff "C-a goes to the line start" "<C-n><C-p><C-e><C-a>" [Cursor (0, 0)]
  , emacsOff "C-e goes to the line end" "<C-e>" [Cursor (0, 29), Want (Just Modal.WantEnd)]
  , emacsOff "C-e then C-n keeps the end" "<C-e><C-n>" [Cursor (1, 4)]
  , emacsOff "C-k kills the whole buffer line" "<C-k>" [Buffer ["", "gggg"], Kill "aaaa bbbb cccc dddd eeee ffff"]
  , plainRows FlavorEmacs "C-n moves a buffer line" wrappedLines "<C-n>" [Cursor (1, 0)]
  ]

data Obs = Obs
  { obsLines :: [T.Text]
  , obsCursor :: (Int, Int)
  , obsKill :: T.Text
  , obsMode :: Modal.Mode
  , obsWant :: Maybe Modal.WantCol
  , obsRows :: Maybe (Int, Int)
  , obsChars :: Maybe ((Int, Int), (Int, Int))
  , obsLinewise :: Bool
  , obsAnchorRow :: Maybe Int
  , obsExtend :: Bool
  }
  deriving (Eq, Show)

observe :: Session -> Obs
observe s =
  let
    ed = sessEd s
  in
    Obs
      { obsLines = Modal.bufferLines ed
      , obsCursor = Modal.cursorRC ed
      , obsKill = Modal.edKill ed
      , obsMode = Modal.edMode ed
      , obsWant = Modal.edWantCol ed
      , obsRows = Modal.selectionRows ed
      , obsChars = Modal.charSelection ed
      , obsLinewise = Modal.edSelKind ed /= Modal.CharSel
      , obsAnchorRow = fmap fst (Modal.edSelAnchor ed)
      , obsExtend = Modal.edExtend ed
      }

viVocabulary :: [Keys]
viVocabulary =
  [ "j"
  , "k"
  , "3j"
  , "2k"
  , "gj"
  , "gk"
  , "0"
  , "g0"
  , "^"
  , "g^"
  , "$"
  , "g$"
  , "2$"
  , "w"
  , "b"
  , "l"
  , "h"
  , "dd"
  , "2dd"
  , "ccx<Esc>"
  , "yy"
  , "2yy"
  , "dj"
  , "dk"
  , "yj"
  , "cjx<Esc>"
  , ">>"
  , ">j"
  , "gUU"
  , "D"
  , "Cx<Esc>"
  , "Y"
  , "p"
  , "P"
  , "x"
  , "u"
  , "<C-r>"
  , "."
  , "Ix<Esc>"
  , "Ax<Esc>"
  , "ox<Esc>"
  , "i<Up>x<Esc>"
  , "a<Down>x<Esc>"
  , "A<Up><Down><Down>x<Esc>"
  , "2i<Down>x<Esc>"
  , "V"
  , "Vj"
  , "Vd"
  , "Vjd"
  , "Vjy"
  , "Vcx<Esc>"
  , "Vjcx<Esc>"
  , "v"
  , "vjd"
  , "<Esc>"
  , "fa"
  , "ta"
  , ";"
  , "J"
  , "S"
  , "G"
  , "gg"
  , "<Down>"
  , "<Up>"
  , "<Home>"
  , "<End>"
  ]

helixVocabulary :: [Keys]
helixVocabulary =
  [ "j"
  , "k"
  , "gj"
  , "gk"
  , "gh"
  , "gl"
  , "gs"
  , "x"
  , "xx"
  , "xd"
  , "xcz<Esc>"
  , "xy"
  , "x~"
  , "xr-"
  , "w"
  , "b"
  , "e"
  , "h"
  , "l"
  , "v"
  , "vj"
  , "vd"
  , "d"
  , "cx<Esc>"
  , "Ix<Esc>"
  , "Ax<Esc>"
  , "ox<Esc>"
  , "p"
  , "P"
  , "u"
  , "U"
  , "<Esc>"
  , ";"
  , "%"
  , "J"
  , ">"
  , "."
  , "i<Up>x<Esc>"
  , "a<Down>x<Esc>"
  , "<Down>"
  , "<Up>"
  , "<Home>"
  , "<End>"
  , "y"
  ]

emacsVocabulary :: [Keys]
emacsVocabulary =
  [ "<C-n>"
  , "<C-p>"
  , "<Down>"
  , "<Up>"
  , "<C-a>"
  , "<C-e>"
  , "<Home>"
  , "<End>"
  , "<C-f>"
  , "<C-b>"
  , "<C-k>"
  , "<C-k><C-k>"
  , "<C-y>"
  , "<C-@>"
  , "<C-w>"
  , "<M-w>"
  , "x"
  , "y"
  , "<BS>"
  , "<CR>"
  , "<C-d>"
  , "<C-_>"
  , "<C-g>"
  ]

vocabularyOf :: Flavor -> [Keys]
vocabularyOf flavor =
  case flavor of
    FlavorVi -> viVocabulary
    FlavorHelix -> helixVocabulary
    FlavorEmacs -> emacsVocabulary

unwrapKeys :: Flavor -> Keys -> Keys
unwrapKeys flavor keys =
  let
    (digits, rest) = span Char.isDigit keys
  in
    case (flavor, rest) of
      (FlavorVi, 'g' : c : more) | c `elem` ("jk0$^" :: String) -> digits ++ (c : more)
      (FlavorHelix, 'g' : c : more) | c `elem` ("jk" :: String) -> c : more
      _ -> keys

data Unwrapped = Unwrapped [T.Text] [Keys]
  deriving (Show)

genLine :: QC.Gen T.Text
genLine =
  T.pack
    <$> QC.resize 12 (QC.listOf (QC.frequency [(5, QC.elements "abc"), (2, pure ' '), (1, QC.elements "-.")]))

genBuffer :: QC.Gen [T.Text]
genBuffer = QC.choose (1, 4) >>= \n -> QC.vectorOf n genLine

unwrappedFor :: Flavor -> QC.Gen Unwrapped
unwrappedFor flavor = do
  ls <- genBuffer
  n <- QC.choose (1, 10)
  keys <- QC.vectorOf n (QC.elements (vocabularyOf flavor))
  pure (Unwrapped ls keys)

shrinkUnwrapped :: Unwrapped -> [Unwrapped]
shrinkUnwrapped (Unwrapped ls keys) =
  [Unwrapped ls ks | ks <- QC.shrinkList (const []) keys, not (null ks)]
    ++ [Unwrapped l2 keys | l2 <- QC.shrinkList (const []) ls, not (null l2)]

propUnwrappedEquivalence :: Flavor -> QC.Property
propUnwrappedEquivalence flavor =
  QC.forAllShrink (unwrappedFor flavor) shrinkUnwrapped $ \(Unwrapped ls keys) ->
    let
      go (onSession, offSession) pending =
        case pending of
          [] -> QC.property True
          k : more ->
            let
              typingText = Modal.edMode (sessEd onSession) == Modal.Insert
              onNext = playFrom flavor onSession k
              offNext = playFrom flavor offSession (if typingText then k else unwrapKeys flavor k)
            in
              QC.counterexample ("after " <> k) (observe onNext QC.=== observe offNext)
                QC..&&. go (onNext, offNext) more
    in
      go (startSession (screenOn 500) ls, startSession (screenOff 500) ls) keys

genOpts :: QC.Gen SoftWrap.WrapOpts
genOpts = do
  width <- QC.choose (3, 12)
  linebreak <- QC.elements [SoftWrap.HardWrap, SoftWrap.WordBreak]
  indent <- QC.elements [SoftWrap.NoBreakIndent, SoftWrap.HangBreakIndent]
  pure (SoftWrap.WrapOpts width 4 linebreak indent)

genWrapLine :: QC.Gen T.Text
genWrapLine =
  T.pack
    <$> QC.resize
      25
      (QC.listOf (QC.frequency [(5, QC.elements "abc"), (3, pure ' '), (1, QC.elements "-."), (1, pure '\20013')]))

genWrapBuffer :: QC.Gen [T.Text]
genWrapBuffer = QC.choose (1, 5) >>= \n -> QC.vectorOf n genWrapLine

genPosition :: [T.Text] -> QC.Gen (Int, Int)
genPosition ls = do
  row <- QC.choose (0, length ls - 1)
  col <- QC.choose (0, T.length (Modal.lineAt ls row))
  pure (row, col)

genWant :: QC.Gen (Maybe Modal.WantCol)
genWant =
  QC.frequency
    [ (3, pure Nothing)
    , (1, pure (Just Modal.WantEnd))
    , (4, Just . Modal.WantCol <$> QC.choose (0, 14))
    ]

genBound :: QC.Gen Modal.CursorBound
genBound = QC.elements [Modal.BoundOpen, Modal.BoundViNormal]

zipperAt :: [T.Text] -> (Int, Int) -> Z.TextZipper T.Text
zipperAt ls pos = Z.moveCursor pos (Z.textZipper ls Nothing)

screenRows :: SoftWrap.WrapOpts -> [T.Text] -> [(Int, SoftWrap.LineLayout, SoftWrap.WrapSeg)]
screenRows opts ls =
  concat
    ( zipWith
        ( \r l ->
            let
              layout = SoftWrap.lineLayout opts l
              allSegs = SoftWrap.wrapSegments layout
              navSegs = case filter (\s -> SoftWrap.wsStart s < SoftWrap.wsEnd s) allSegs of
                [] -> allSegs
                xs -> xs
            in
              map (\seg -> (r, layout, seg)) navSegs
        )
        [0 ..]
        ls
    )

screenIndex :: SoftWrap.WrapOpts -> [T.Text] -> (Int, Int) -> Int
screenIndex opts ls (row, col) =
  let
    seg = SoftWrap.screenLineOf (SoftWrap.lineLayout opts (Modal.lineAt ls row)) col
  in
    Maybe.fromMaybe 0 (List.findIndex (\(r, _, s) -> r == row && SoftWrap.wsScreenRow s == SoftWrap.wsScreenRow seg) (screenRows opts ls))

segmentText :: T.Text -> SoftWrap.WrapSeg -> T.Text
segmentText line seg = T.take (SoftWrap.wsEnd seg - SoftWrap.wsStart seg) (T.drop (SoftWrap.wsStart seg) line)

lastColOf :: Modal.CursorBound -> SoftWrap.WrapSeg -> Int
lastColOf bound seg =
  if bound == Modal.BoundOpen && SoftWrap.wsIsLast seg
    then SoftWrap.wsEnd seg
    else max (SoftWrap.wsStart seg) (SoftWrap.wsEnd seg - 1)

modelScreenStep ::
  Modal.CursorBound ->
  SoftWrap.WrapOpts ->
  [T.Text] ->
  (Int, Int) ->
  Int ->
  Maybe Modal.WantCol ->
  ((Int, Int), Modal.WantCol, Bool)
modelScreenStep bound opts ls (row, col) delta mWant =
  let
    rows = screenRows opts ls
    hereLayout = SoftWrap.lineLayout opts (Modal.lineAt ls row)
    width = max 1 (SoftWrap.woWidth opts)
    ix = screenIndex opts ls (row, col)
    target = max 0 (min (length rows - 1) (ix + delta))
    want =
      Maybe.fromMaybe
        (Modal.WantCol (SoftWrap.windowColumn hereLayout col))
        mWant
    (tr, tLayout, tSeg) = rows !! target
    landed =
      case want of
        Modal.WantEnd -> lastColOf bound tSeg
        Modal.WantCol c ->
          max
            (SoftWrap.wsStart tSeg)
            (min (lastColOf bound tSeg) (SoftWrap.windowColumnAt tLayout (SoftWrap.wsScreenRow tSeg * width + (c `mod` width))))
    nextWant =
      case want of
        Modal.WantEnd -> Modal.WantEnd
        Modal.WantCol c -> Modal.WantCol (SoftWrap.wsScreenRow tSeg * width + (c `mod` width))
  in
    if target == ix then ((row, col), want, False) else ((tr, landed), nextWant, True)

data StepCase = StepCase
  { stepBound :: Modal.CursorBound
  , stepOpts :: SoftWrap.WrapOpts
  , stepLines :: [T.Text]
  , stepPos :: (Int, Int)
  , stepDelta :: Int
  , stepWant :: Maybe Modal.WantCol
  }
  deriving (Show)

instance QC.Arbitrary StepCase where
  arbitrary = do
    ls <- genWrapBuffer
    StepCase <$> genBound <*> genOpts <*> pure ls <*> genPosition ls <*> QC.choose (-7, 7) <*> genWant

propScreenStepModel :: StepCase -> QC.Property
propScreenStepModel c =
  let
    z = zipperAt (stepLines c) (stepPos c)
    (z2, want, moved) = Modal.screenLineStep (stepBound c) (stepOpts c) (stepDelta c) (stepWant c) z
    (pos, wantModel, movedModel) =
      modelScreenStep (stepBound c) (stepOpts c) (stepLines c) (stepPos c) (stepDelta c) (stepWant c)
  in
    QC.conjoin
      [ Z.cursorPosition z2 QC.=== pos
      , want QC.=== wantModel
      , moved QC.=== movedModel
      , Z.getText z2 QC.=== stepLines c
      ]

propScreenStepRoundTrip :: StepCase -> QC.Property
propScreenStepRoundTrip c =
  let
    delta = abs (stepDelta c)
    z = zipperAt (stepLines c) (stepPos c)
    opts = stepOpts c
    (down, want, _) = Modal.screenLineStep (stepBound c) opts delta (stepWant c) z
    (back, wantBack, _) = Modal.screenLineStep (stepBound c) opts (negate delta) (Just want) down
    rowsBelow = length (screenRows opts (stepLines c)) - 1 - screenIndex opts (stepLines c) (stepPos c)
    w = max 1 (SoftWrap.woWidth opts)
    screenColOf x = case x of
      Modal.WantEnd -> Nothing
      Modal.WantCol v -> Just (v `mod` w)
  in
    QC.counterexample "only checks moves that did not hit the end" $
      (delta > rowsBelow)
        QC..||. ( QC.conjoin
                    [ screenIndex opts (stepLines c) (Z.cursorPosition back) QC.=== screenIndex opts (stepLines c) (stepPos c)
                    , screenColOf wantBack QC.=== screenColOf want
                    ]
                )

modelBufferStep ::
  Modal.CursorBound ->
  Maybe SoftWrap.WrapOpts ->
  [T.Text] ->
  (Int, Int) ->
  Int ->
  Maybe Modal.WantCol ->
  ((Int, Int), Modal.WantCol)
modelBufferStep bound mOpts ls (row, col) delta mWant =
  let
    here = case mOpts of
      Just opts -> SoftWrap.windowColumn (SoftWrap.lineLayout opts (Modal.lineAt ls row)) col
      Nothing -> col
    want = Maybe.fromMaybe (Modal.WantCol here) mWant
    target = max 0 (min (length ls - 1) (row + delta))
    line = Modal.lineAt ls target
    len = T.length line
    lastCol = if bound == Modal.BoundOpen then len else max 0 (len - 1)
    landed =
      case want of
        Modal.WantEnd -> lastCol
        Modal.WantCol c ->
          min lastCol (maybe c (\opts -> SoftWrap.windowColumnAt (SoftWrap.lineLayout opts line) c) mOpts)
  in
    if target == row then ((row, col), want) else ((target, landed), want)

propBufferStepModel :: StepCase -> QC.Property
propBufferStepModel c =
  let
    z = zipperAt (stepLines c) (stepPos c)
    check mOpts =
      let
        (z2, want) = Modal.bufferLineStep (stepBound c) mOpts (stepDelta c) (stepWant c) z
        (pos, wantModel) = modelBufferStep (stepBound c) mOpts (stepLines c) (stepPos c) (stepDelta c) (stepWant c)
      in
        QC.conjoin [Z.cursorPosition z2 QC.=== pos, want QC.=== wantModel, Z.getText z2 QC.=== stepLines c]
  in
    QC.conjoin [check Nothing, check (Just (stepOpts c))]

propUnwrappedStepsAgree :: StepCase -> QC.Property
propUnwrappedStepsAgree c =
  let
    opts = (stepOpts c) {SoftWrap.woWidth = 500}
    z = zipperAt (stepLines c) (stepPos c)
    (zs, wantS, _) = Modal.screenLineStep (stepBound c) opts (stepDelta c) (stepWant c) z
    (zb, wantB) = Modal.bufferLineStep (stepBound c) (Just opts) (stepDelta c) (stepWant c) z
  in
    QC.conjoin [Z.cursorPosition zs QC.=== Z.cursorPosition zb, wantS QC.=== wantB]

data DeleteCase = DeleteCase [T.Text] (Int, Int) (Int, Int)
  deriving (Show)

instance QC.Arbitrary DeleteCase where
  arbitrary = do
    ls <- genWrapBuffer
    a <- genPosition ls
    b <- genPosition ls
    pure (DeleteCase ls (min a b) (max a b))

flatOffset :: [T.Text] -> (Int, Int) -> Int
flatOffset ls (r, c) = sum (map ((+ 1) . T.length) (take r ls)) + c

propDeleteHalfOpen :: DeleteCase -> QC.Property
propDeleteHalfOpen (DeleteCase ls lo hi) =
  let
    st = (Modal.newEdState 0 ls) {Modal.edZipper = zipperAt ls lo}
    after = Modal.deleteHalfOpen lo hi st
    flat = T.intercalate "\n" ls
    expected = T.take (flatOffset ls lo) flat <> T.drop (flatOffset ls hi) flat
    newRow = Modal.lineAt (Modal.bufferLines after) (fst lo)
  in
    QC.conjoin
      [ T.intercalate "\n" (Modal.bufferLines after) QC.=== expected
      , Modal.cursorRC after QC.=== (fst lo, min (snd lo) (T.length newRow))
      ]

data SelectionCase = SelectionCase SoftWrap.WrapOpts [T.Text] (Int, Int) (Int, Int)
  deriving (Show)

instance QC.Arbitrary SelectionCase where
  arbitrary = do
    ls <- genWrapBuffer
    SelectionCase <$> genOpts <*> pure ls <*> genPosition ls <*> genPosition ls

selectionState :: SelectionCase -> Modal.EdState
selectionState (SelectionCase opts ls anchor cursor) =
  (Modal.newEdState 0 ls)
    { Modal.edRowLayout = SoftWrap.WrappedRows opts SoftWrap.ScreenLineOn
    , Modal.edZipper = zipperAt ls cursor
    , Modal.edSelAnchor = Just anchor
    , Modal.edSelKind = Modal.ScreenLineSel
    }

coveredSegments :: SelectionCase -> [(Int, SoftWrap.LineLayout, SoftWrap.WrapSeg)]
coveredSegments (SelectionCase opts ls anchor cursor) =
  let
    a = screenIndex opts ls anchor
    b = screenIndex opts ls cursor
  in
    take (abs (a - b) + 1) (drop (min a b) (screenRows opts ls))

rowPieces :: [T.Text] -> [(Int, SoftWrap.LineLayout, SoftWrap.WrapSeg)] -> [(Int, T.Text)]
rowPieces ls covered =
  let
    rowsTouched = List.nub [r | (r, _, _) <- covered]
  in
    map (\r -> (r, T.concat [segmentText (Modal.lineAt ls r) seg | (r2, _, seg) <- covered, r2 == r])) rowsTouched

propScreenYank :: SelectionCase -> QC.Property
propScreenYank c@(SelectionCase _ ls _ _) =
  let
    pieces = map snd (rowPieces ls (coveredSegments c))
  in
    Modal.edKill (Modal.yankInto (selectionState c)) QC.=== T.intercalate "\n" pieces <> "\n"

propScreenDelete :: SelectionCase -> QC.Property
propScreenDelete c@(SelectionCase _ ls _ _) =
  let
    covered = coveredSegments c
    touched = map fst (rowPieces ls covered)
    (lr, hr) = (minimum touched, maximum touched)
    (_, _, firstSeg) = covered !! 0
    (_, _, lastSeg) = covered !! (length covered - 1)
    wholeRows = SoftWrap.wsScreenRow firstSeg == 0 && SoftWrap.wsIsLast lastSeg
    keptBefore = T.take (SoftWrap.wsStart firstSeg) (Modal.lineAt ls lr)
    keptAfter = T.drop (SoftWrap.wsEnd lastSeg) (Modal.lineAt ls hr)
    rest = take lr ls ++ drop (hr + 1) ls
    expected =
      if wholeRows
        then (if null rest then [""] else rest)
        else take lr ls ++ [keptBefore <> keptAfter] ++ drop (hr + 1) ls
  in
    Modal.bufferLines (Modal.deleteSel (selectionState c)) QC.=== expected

propScreenToggleCase :: SelectionCase -> QC.Property
propScreenToggleCase c@(SelectionCase _ ls _ _) =
  let
    covered = coveredSegments c
    flipChar ch
      | Char.isUpper ch = Char.toLower ch
      | Char.isLower ch = Char.toUpper ch
      | otherwise = ch
    isCovered r seg =
      any (\(r2, _, s) -> r2 == r && SoftWrap.wsScreenRow s == SoftWrap.wsScreenRow seg) covered
    expectedRow r l =
      let
        layout = SoftWrap.lineLayout (coverOpts c) l
      in
        T.concat
          [ (if isCovered r seg then T.map flipChar else id) (segmentText l seg)
          | seg <- SoftWrap.wrapSegments layout
          ]
  in
    Modal.bufferLines (Modal.toggleCase (selectionState c)) QC.=== zipWith expectedRow [0 ..] ls

coverOpts :: SelectionCase -> SoftWrap.WrapOpts
coverOpts (SelectionCase opts _ _ _) = opts

propScreenRowsAgree :: SelectionCase -> QC.Property
propScreenRowsAgree c@(SelectionCase _ _ anchor cursor) =
  let
    st = selectionState c
  in
    QC.conjoin
      [ Modal.selectionRows st QC.=== Just (min (fst anchor) (fst cursor), max (fst anchor) (fst cursor))
      , Modal.lineSelectionRows st QC.=== Nothing
      , Modal.charSelection st QC.=== Nothing
      , fmap fst (Modal.screenLineSelection st) QC.=== Just (min anchor cursor)
      ]

properties :: [(String, QC.Property)]
properties =
  [ ("Vi: with no row wrapping, screen lines act as buffer lines", propUnwrappedEquivalence FlavorVi)
  , ("Helix: with no row wrapping, screen lines act as buffer lines", propUnwrappedEquivalence FlavorHelix)
  , ("Emacs: with no row wrapping, screen lines act as buffer lines", propUnwrappedEquivalence FlavorEmacs)
  , ("screenLineStep agrees with the list of screen lines", QC.property propScreenStepModel)
  , ("screenLineStep down and back up returns to the same screen line", QC.property propScreenStepRoundTrip)
  , ("bufferLineStep agrees with the list of buffer lines", QC.property propBufferStepModel)
  , ("screen and buffer steps agree when nothing wraps", QC.property propUnwrappedStepsAgree)
  , ("deleteHalfOpen removes exactly the half-open range", QC.property propDeleteHalfOpen)
  , ("a screen-line selection yanks the text of its screen lines as a line", QC.property propScreenYank)
  , ("a screen-line selection deletes the text of its screen lines", QC.property propScreenDelete)
  , ("a screen-line selection flips the case of its screen lines only", QC.property propScreenToggleCase)
  , ("a screen-line selection reports its rows and no others", QC.property propScreenRowsAgree)
  ]

tests :: [(String, QC.Property)]
tests = viScenarios ++ helixScenarios ++ emacsScenarios ++ properties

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
  putStrLn (show (length (filter id results)) ++ "/" ++ show (length results) ++ " screen-line checks passed")
  pure (and results)

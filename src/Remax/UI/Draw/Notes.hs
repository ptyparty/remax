{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

module Remax.UI.Draw.Notes
  ( notePopupLayer
  , notePopupPane
  , popupTitle
  , notePopupHint
  , InlineBox (..)
  , inlineBox
  ) where

import Brick ((<+>))
import Brick qualified as Brick
import Brick.Types qualified as BrickTypes
import Data.Maybe qualified as Maybe
import Data.Text qualified as T
import Graphics.Vty qualified as V
import Remax.Config qualified as Config
import Remax.Conversation qualified as Conv
import Remax.Modal qualified as Modal
import Remax.SoftWrap qualified as SoftWrap
import Remax.Store qualified as Store
import Remax.UI.Action.Notes qualified as NoteAction
import Remax.UI.Action.Rebase qualified as Rebase
import Remax.UI.Core.Attrs qualified as Attrs
import Remax.UI.Core.Ink qualified as Ink
import Remax.UI.Core.Markdown qualified as Markdown
import Remax.UI.Core.Threads qualified as Threads
import Remax.UI.Core.Types qualified as Types
import Remax.UI.Core.View qualified as View
import Remax.UI.Core.Widgets qualified as Widgets
import Remax.Zipper qualified as Z

notePopupLayer :: Types.St -> Types.NotePopup -> BrickTypes.Widget Types.Name
notePopupLayer st np =
  BrickTypes.Widget BrickTypes.Greedy BrickTypes.Greedy $ do
    ctx <- BrickTypes.getContext
    let
      boxWidth = NoteAction.popupBoxWidth (BrickTypes.availWidth ctx)
      bodyRows = max 6 (BrickTypes.availHeight ctx - 14)
    BrickTypes.render $
      Widgets.floatFrame (popupTitle np) (notePopupHint st np) $
        Brick.hLimit boxWidth $
          Brick.padRight Brick.Max $
            Brick.vLimit bodyRows (notePopupPane st np boxWidth bodyRows)

notePopupHint :: Types.St -> Types.NotePopup -> T.Text
notePopupHint st = popupHint (Config.cfgKeys (Types.stConfig st)) (Types.flagRule st)

notePopupPane :: Types.St -> Types.NotePopup -> Int -> Int -> BrickTypes.Widget Types.Name
notePopupPane st np boxWidth bodyRows =
  let
    ed = Types.npEd np
    targetRows = popupTargetRows st np
    choiceRows = choiceList np
    -- the editor keeps its room first; the transcript takes what is
    -- left, and gives up its oldest posts to fit rather than
    -- squeezing the box you are typing in
    rows = SoftWrap.softRows (NoteAction.popupRowWidth boxWidth) (Modal.bufferLines ed)
    editorRows = max 3 (min 10 (length rows + 1))
    budget = bodyRows - editorRows - length targetRows - length choiceRows - 1
    transcript = case Types.npPurpose np of
      Types.WorkFor wp -> workRows st (Modal.edMode ed) (boxWidth - 2) budget wp
      _ -> []
  in
    Brick.vBox (targetRows ++ transcript ++ [Brick.vLimit editorRows (noteBodyWidget ed rows)] ++ choiceRows)

popupTitle :: Types.NotePopup -> T.Text
popupTitle np =
  case Types.npPurpose np of
    Types.AmendMessage _ -> "amend"
    Types.WorkFor wp -> workTitle wp
    Types.NoteOn plan ->
      let
        verb = case Types.planVerdict plan of
          Store.Flagged -> "! flag"
          _ -> "? ask"
        target = case Types.safeIdx (Types.planChoices plan) (Types.planChosen plan) of
          Just Types.NewNote -> "new note"
          Just (Types.ReplyNote _) -> "reply"
          Just (Types.JoinNote _) -> "join"
          Just (Types.ReplyOutdated _) -> "reply"
          Nothing -> "new note"
      in
        verb <> " \183 " <> Threads.anchorPlace (Conv.OnLines (Types.planSpan plan)) <> " \183 " <> target

popupHint :: Config.KeyMode -> Types.FlagRule -> Types.NotePopup -> T.Text
popupHint keys rule np =
  let
    mode = Modal.edMode (Types.npEd np)
  in
    case Types.npPurpose np of
      Types.AmendMessage _ -> editorHint keys mode "amends" [] []
      Types.WorkFor wp -> workHint keys rule mode wp
      Types.NoteOn plan ->
        let
          targets =
            case (length (Types.planChoices plan) > 1, keys) of
              (False, _) -> ([], [])
              (True, Config.KeysEmacs) -> (["M-n M-p changes the target"], ["M-n M-p changes the target"])
              (True, _) -> (["Esc Tab changes the target"], ["Tab S-Tab changes the target"])
        in
          editorHint keys mode "saves" (fst targets) (snd targets)

editorHint :: Config.KeyMode -> Modal.Mode -> T.Text -> [T.Text] -> [T.Text] -> T.Text
editorHint keys mode verb typing normal =
  T.intercalate " \183 " $
    case mode of
      Modal.Insert -> ["Esc \9166 " <> verb] ++ typing ++ [Types.cancelKeyText keys <> " discards"]
      Modal.Normal -> ["\9166 " <> verb] ++ normal ++ ["i edits", "Esc discards"]

-- which line the conversation is about; the popup never used to say
popupTargetRows :: Types.St -> Types.NotePopup -> [BrickTypes.Widget Types.Name]
popupTargetRows st np =
  case Types.npPurpose np of
    Types.AmendMessage target -> amendTargetRows st target
    Types.WorkFor wp -> [Brick.withAttr Attrs.hintAttr (Brick.txt (Types.wpPlace wp)), Brick.txt " "]
    Types.NoteOn plan ->
      let
        lineSpan = Types.planSpan plan
        decl = case Types.currentFileMay st of
          Just fv -> case View.declAt (Modal.bufferLines (Types.fvEd fv)) (fst (Modal.cursorRC (Types.fvEd fv))) of
            Just d -> " \183 " <> View.declName d
            Nothing -> ""
          Nothing -> ""
        range = snd (T.breakOnEnd ":" (Threads.anchorPlace (Conv.OnLines lineSpan)))
      in
        [ Brick.withAttr Attrs.hintAttr (Brick.txt (Conv.spanPath lineSpan <> ":" <> range <> decl))
        , Brick.txt " "
        ]

-- The `goes to` list under the editor: where the text lands, with the
-- chosen row marked.
choiceList :: Types.NotePopup -> [BrickTypes.Widget Types.Name]
choiceList np =
  let
    row chosen i label =
      Brick.withAttr
        (if i == chosen then Attrs.noteInlineAttr else Attrs.hintAttr)
        (Brick.txt ((if i == chosen then "\9656 " else "  ") <> label))
    listed chosen labels =
      case labels of
        [] -> []
        [_] -> []
        _ -> Brick.txt " " : Brick.withAttr Attrs.hintAttr (Brick.txt "goes to") : zipWith (row chosen) [0 ..] labels
  in
    case Types.npPurpose np of
      Types.NoteOn plan ->
        listed (Types.planChosen plan) (map (NoteAction.choiceLabel (Types.planSpan plan)) (Types.planChoices plan))
      Types.WorkFor wp ->
        listed (Types.wpChosen wp) (map threadLabel (Types.wpChoices wp))
      Types.AmendMessage _ -> []

threadLabel :: Conv.Conversation -> T.Text
threadLabel conv =
  let
    first = maybe "" (Markdown.firstLine . Conv.postBody) (Maybe.listToMaybe (Conv.convPosts conv))
    author = maybe "" (Threads.authorName . Conv.postAuthor) (Maybe.listToMaybe (Conv.convPosts conv))
  in
    "thread on " <> Threads.anchorPlace (Conv.convAnchor conv) <> " \183 " <> author <> " \183 " <> first

workTitle :: Types.WorkPopup -> T.Text
workTitle wp =
  case Types.wpAction wp of
    Types.ReplyTo _ author -> "reply \183 to " <> author
    Types.AskOn r _ -> remarkWord r <> " \183 the agent"
    Types.AnswerNote _ -> "reply \183 the agent"
    Types.CommentOn anchor -> "comment \183 " <> Threads.anchorPlace anchor
    Types.EditPending _ origin -> case origin of
      Types.ReplyOrigin author -> "reply \183 to " <> author
      Types.CommentOrigin -> "comment \183 " <> T.takeWhile (/= ' ') (Types.wpPlace wp)
      Types.AskOrigin -> "ask \183 the agent"
    Types.EditNote _ -> "edit \183 your note"
    Types.TakeProposal _ target author -> Threads.takenAs target author <> " \183 from the proposal"
    Types.EditPosted _ _ -> "edit \183 your comment on GitHub"

foldKey :: Config.KeyMode -> T.Text
foldKey keys =
  case keys of
    Config.KeysEmacs -> "C-c z"
    _ -> "za"

workHint :: Config.KeyMode -> Types.FlagRule -> Modal.Mode -> Types.WorkPopup -> T.Text
workHint keys rule mode wp =
  let
    remarks = case rule of
      Types.FlagsAllowed -> "? asks or ! flags for the agent instead"
      Types.FlagsRefused -> "? asks the agent instead"
    flag = case rule of
      Types.FlagsAllowed -> ["! flags for the agent instead"]
      Types.FlagsRefused -> []
    sha = ["C-g inserts a sha"]
    (verb, typing, normal) = case Types.wpAction wp of
      Types.ReplyTo _ _ -> ("queues for :submit", sha, [remarks])
      Types.AskOn Types.AskRemark target -> ("saves", sha, flag ++ [replyInstead target])
      Types.AskOn Types.FlagRemark target -> ("saves", sha, ["? asks the agent instead", replyInstead target])
      Types.AnswerNote _ -> ("saves", sha, [remarks <> ", marking the lines"])
      Types.CommentOn (Conv.OnLines _) -> ("saves", sha ++ ["C-s inserts a suggestion"], [])
      Types.CommentOn _ -> ("saves", sha, [])
      Types.EditPending _ _ -> ("saves", sha, [])
      Types.EditNote _ -> ("saves", sha, [])
      Types.TakeProposal _ (Conv.NewThread _ _) _ -> ("queues for :submit", sha, ["the proposal becomes your comment"])
      Types.TakeProposal {} -> ("queues for :submit", sha, ["the proposal becomes your reply"])
      Types.EditPosted _ _ -> ("edits on GitHub at once", sha, [])
  in
    editorHint keys mode verb typing normal

replyInstead :: Conv.Target -> T.Text
replyInstead target =
  case target of
    Conv.OnLinesOnly {} -> "r replies without marking the lines"
    _ -> "r replies on GitHub instead"

-- The thread's log above the editor: the newest two posts in full,
-- older ones collapsed to one line each, then the rule naming what
-- the text becomes.
workRows :: Types.St -> Modal.Mode -> Int -> Int -> Types.WorkPopup -> [BrickTypes.Widget Types.Name]
workRows st mode width budget wp =
  let
    conv = Types.wpConv wp >>= \cid -> Conv.conversationFor cid (Types.stConversations st)
    posts = maybe [] (filter shownInLog . Conv.convPosts) conv
    shownInLog p = case Conv.postState p of
      Conv.Posted {} -> True
      Conv.Local _ -> True
      _ -> False
    column = Threads.nameColumn (map (Threads.authorName . Conv.postAuthor) posts)
    (opening, rest) = splitAt 1 posts
    (older, newest) = splitAt (max 0 (length rest - 2)) rest
    collapsed p =
      Brick.withAttr
        Attrs.hintAttr
        ( Brick.txt
            ( Widgets.clipT
                width
                ( "\8942 "
                    <> Threads.authorName (Conv.postAuthor p)
                    <> " \183 "
                    <> ageOf p
                    <> " \183 "
                    <> Markdown.firstLine (Conv.postBody p)
                    <> "\8230"
                )
            )
        )
    ageOf p = case Conv.postState p of
      Conv.Posted _ at _ -> Threads.ageText (Types.stNow st) at
      Conv.Local _ -> "local"
      _ -> ""
    full p =
      let
        bodyWidth = max 12 (width - column - 3 - 9)
        rendered = Markdown.render Markdown.Folded bodyWidth (Conv.postBody p)
        rows = if null rendered then [Markdown.plainRow ""] else rendered
        height = length rows
        authorAttr = Threads.authorInk (Conv.postAuthor p)
        row (j, r) =
          Brick.hBox
            ( [ Brick.withAttr authorAttr (Brick.txt (Threads.nameCell column (if j == (0 :: Int) then Threads.authorName (Conv.postAuthor p) else "")))
              , Brick.withAttr authorAttr (Brick.txt (" " <> Threads.railGlyph "\9474" height j <> " "))
              ]
                ++ map (\seg -> Brick.withAttr (Markdown.segAttr seg) (Brick.txt (Markdown.segText seg))) (Markdown.rowSegments r)
                ++ (if j == 0 then [Brick.withAttr Attrs.hintAttr (Brick.txt ("  " <> ageOf p))] else [])
            )
      in
        map row (zip [0 ..] rows)
    room = budget - 2
    (logRows, foldHint) = case Types.wpLog wp of
      Types.FoldedLog ->
        (concatMap full opening ++ map collapsed older ++ concatMap full newest, if null older then "" else " \183 " <> foldKey (Config.cfgKeys (Types.stConfig st)) <> " unfolds")
      Types.UnfoldedLog ->
        (concatMap full posts, " \183 " <> foldKey (Config.cfgKeys (Types.stConfig st)) <> " folds")
    scrollKeys = case mode of
      Modal.Normal -> "j/k"
      Modal.Insert -> "\8593/\8595"
    scrollHint = if length logRows > room then " \183 " <> scrollKeys <> " scrolls" else ""
    logView =
      Brick.vLimit (max 1 (min room (length logRows))) $
        Brick.viewport Types.PopupLogVP Brick.Vertical (Brick.vBox logRows)
    rule =
      Brick.withAttr Attrs.hintAttr (Brick.txt (Widgets.clipT width ("\9472 " <> ruleText wp <> foldHint <> scrollHint <> " " <> T.replicate width "\9472")))
  in
    if null logRows
      then [rule, Brick.txt " "]
      else [logView, Brick.txt " ", rule, Brick.txt " "]

ruleText :: Types.WorkPopup -> T.Text
ruleText wp =
  case Types.wpAction wp of
    Types.ReplyTo _ author -> "reply to " <> author <> " \183 waits for :submit"
    Types.AskOn r _ -> remarkWord r <> " the agent"
    Types.AnswerNote _ -> "reply to the agent"
    Types.CommentOn _ -> "comment \183 waits for :submit"
    Types.EditPending _ origin -> case origin of
      Types.ReplyOrigin author -> "your reply to " <> author <> " \183 waits for :submit"
      Types.CommentOrigin -> "your comment \183 waits for :submit"
      Types.AskOrigin -> "ask the agent"
    Types.EditNote _ -> "your note \183 saving rewrites it"
    Types.TakeProposal _ target author -> Threads.takenAs target author <> " \183 waits for :submit"
    Types.EditPosted _ _ -> "your posted comment \183 edits on GitHub when you save"

-- an amend that quietly stages files is the surprise this is here
-- to remove: say what folds in before ⏎ does it
amendTargetRows :: Types.St -> Types.AmendTarget -> [BrickTypes.Widget Types.Name]
amendTargetRows st target =
  case target of
    Types.AmendStoppedCommit ->
      [ Brick.withAttr Attrs.hintAttr (Brick.txt "the stopped commit \183 :continue commits it with this message")
      , Brick.txt " "
      ]
    Types.AmendHead folding -> amendHeadRows st folding

amendHeadRows :: Types.St -> [FilePath] -> [BrickTypes.Widget Types.Name]
amendHeadRows st folding
  | null folding =
      [ Brick.withAttr
          Attrs.hintAttr
          ( Brick.txt
              ( case Types.stRebase st of
                  Just _ -> "message only \183 :continue folds in this stop's edits"
                  Nothing -> "message only \183 nothing else has changed"
              )
          )
      , Brick.txt " "
      ]
  | otherwise =
      Brick.withAttr Attrs.hintAttr (Brick.txt ("folding in " <> Rebase.fileCountLabel (length folding) <> ":"))
        : map (\f -> Brick.withAttr Attrs.noteInlineAttr (Brick.txt ("  " <> T.pack f))) (take 8 folding)
        ++ [ Brick.withAttr Attrs.hintAttr (Brick.txt ("  \8230 and " <> Types.tshow (length folding - 8) <> " more"))
           | length folding > 8
           ]
        ++ [Brick.txt " "]

-- selections paint here the same way they do in the main buffer:
-- whole rows for x, column spans for v
noteBodyWidget :: Modal.EdState -> [SoftWrap.SoftRow] -> BrickTypes.Widget Types.Name
noteBodyWidget ed rows =
  BrickTypes.Widget BrickTypes.Greedy BrickTypes.Greedy $ do
    ctx <- BrickTypes.getContext
    let
      (cr, cc) = Modal.cursorRC ed
      (cursorIx, _) = SoftWrap.cursorSoftRow cr cc rows
      height = max 1 (BrickTypes.availHeight ctx)
      availW = max 1 (BrickTypes.availWidth ctx)
      top = max 0 (cursorIx - height + 1)
      cursorAt = Brick.Location (rowCursorColumn availW ed cc, cursorIx - top)
    BrickTypes.render $
      Brick.showCursor Types.TheCursor cursorAt $
        Brick.vBox (map (paintSoftRow ed) (take height (drop top rows)))

paintSoftRow :: Modal.EdState -> SoftWrap.SoftRow -> BrickTypes.Widget Types.Name
paintSoftRow ed row =
  let
    text = SoftWrap.srText row
    lead = T.replicate (SoftWrap.srLeadCols row) " "
    vcol0 = SoftWrap.srStartVcol row
    expanded = lead <> fst (SoftWrap.expandTabsAt 4 vcol0 text)
    plain = Brick.txt (Widgets.padT expanded)
    inLineSel = rowLineSelected ed row
  in
    if inLineSel
      then Brick.withDefAttr Attrs.selAttr plain
      else case spanFor (Modal.charSelection ed) row of
        Nothing -> plain
        Just (start, mEnd) -> selectedLine lead vcol0 text start mEnd

rowLineSelected :: Modal.EdState -> SoftWrap.SoftRow -> Bool
rowLineSelected ed row =
  let
    line = SoftWrap.srLine row
    inRows = case Modal.lineSelectionRows ed of
      Just (a, b) -> line >= a && line <= b
      Nothing -> False
    inScreenLines = case Modal.screenLineSelection ed of
      Just ((lr, lc), (hr, hc)) ->
        let
          end = SoftWrap.srStart row + T.length (SoftWrap.srText row)
          continues = case SoftWrap.srEnd row of
            SoftWrap.LineContinues -> True
            SoftWrap.LineEnds -> False
          beforeFirst = line == lr && lc >= end && continues
          afterLast = line == hr && SoftWrap.srStart row > hc
        in
          line >= lr && line <= hr && not beforeFirst && not afterLast
      Nothing -> False
  in
    inRows || inScreenLines

rowCursorColumn :: Int -> Modal.EdState -> Int -> Int
rowCursorColumn width ed cc =
  let
    layout = SoftWrap.lineLayout (SoftWrap.defaultWrapOpts width) (Z.currentLine (Modal.edZipper ed))
  in
    snd (SoftWrap.cursorScreenPos layout cc)

spanFor :: Maybe ((Int, Int), (Int, Int)) -> SoftWrap.SoftRow -> Maybe (Int, Maybe Int)
spanFor charSel row = do
  ((lr, lc), (hr, hc)) <- charSel
  let
    i = SoftWrap.srLine row
    start = if i == lr then lc - SoftWrap.srStart row else 0
    end = if i == hr then Just (hc - SoftWrap.srStart row) else Nothing
    pastRow = case SoftWrap.srEnd row of
      SoftWrap.LineContinues -> start >= T.length (SoftWrap.srText row)
      SoftWrap.LineEnds -> False
  if i < lr || i > hr || pastRow || maybe False (< 0) end
    then Nothing
    else Just (max 0 start, end)

selectedLine :: T.Text -> Int -> T.Text -> Int -> Maybe Int -> BrickTypes.Widget Types.Name
selectedLine lead vcol0 l start mEnd =
  let
    (pre0, rest) = T.splitAt start l
    (mid0, post0) = case mEnd of
      Nothing -> (rest, T.empty)
      Just e -> T.splitAt (e + 1 - start) rest
    (pre, vcol1) = SoftWrap.expandTabsAt 4 vcol0 pre0
    (mid, vcol2) = SoftWrap.expandTabsAt 4 vcol1 mid0
    (post, _) = SoftWrap.expandTabsAt 4 vcol2 post0
    midW = if T.null mid then Brick.txt " " else Brick.txt mid
  in
    Brick.txt (lead <> pre) <+> Brick.withDefAttr Attrs.selAttr midW <+> Brick.txt post

data InlineBox = InlineBox
  { ibRows :: [V.Image]
  , ibCursorRow :: Int
  , ibCursorCol :: Int
  }

inlineBox :: Types.St -> Types.NotePopup -> Ink.PenSet -> Int -> InlineBox
inlineBox st np pens boxWidth =
  let
    ed = Types.npEd np
    inner = View.boxInnerWidth boxWidth
    rows = SoftWrap.softRows inner (Modal.bufferLines ed)
    (cr, cc) = Modal.cursorRC ed
    (cursorIx, _) = SoftWrap.cursorSoftRow cr cc rows
    height = max 1 (min 10 (length rows))
    top = max 0 (cursorIx - height + 1)
    frame = Ink.penFor pens Attrs.hintAttr
    side text = Ink.inkT 2 frame text
    editorRow row =
      V.horizCat [side "\9474 ", softRowInk pens ed inner row, side " \9474"]
    rule = T.replicate boxWidth "\9472"
    topRow =
      let
        title = Widgets.clipT (max 1 (boxWidth - 5)) (inlineTitle np)
        others = case fitAlternatives (boxWidth - 7 - T.length title) (inlineAlternatives np) of
          "" -> ""
          listed -> " " <> listed <> " "
        fill = max 1 (boxWidth - 4 - T.length title - T.length others)
      in
        V.horizCat
          [ Ink.inkT 2 frame "\9484 "
          , Ink.inkT boxWidth (Ink.penFor pens Attrs.noteInlineAttr) title
          , Ink.inkT boxWidth frame (" " <> T.take fill rule <> others <> "\9488")
          ]
    bottomRow =
      let
        hint = Widgets.clipT (boxWidth - 5) (notePopupHint st np)
      in
        Ink.inkT boxWidth frame ("\9492 " <> hint <> " " <> T.take (max 1 (boxWidth - 4 - T.length hint)) rule <> "\9496")
  in
    InlineBox
      { ibRows = topRow : map editorRow (take height (drop top rows)) ++ [bottomRow]
      , ibCursorRow = 1 + cursorIx - top
      , ibCursorCol = 2 + rowCursorColumn inner ed cc
      }

softRowInk :: Ink.PenSet -> Modal.EdState -> Int -> SoftWrap.SoftRow -> V.Image
softRowInk pens ed width row =
  let
    raw = SoftWrap.srText row
    vcol0 = SoftWrap.srStartVcol row
    lead = T.replicate (SoftWrap.srLeadCols row) " "
    plain = Ink.penPlain pens
    selected = Ink.penFor pens Attrs.selAttr
    inLineSel = rowLineSelected ed row
    expanded = lead <> fst (SoftWrap.expandTabsAt 4 vcol0 raw)
  in
    if inLineSel
      then Ink.fitRow selected width (Ink.inkT width selected expanded)
      else case spanFor (Modal.charSelection ed) row of
        Nothing -> Ink.fitRow plain width (Ink.inkT width plain expanded)
        Just (start, mEnd) ->
          let
            (pre0, rest) = T.splitAt start raw
            (mid0, post0) = case mEnd of
              Nothing -> (rest, T.empty)
              Just e -> T.splitAt (e + 1 - start) rest
            (pre, vcol1) = SoftWrap.expandTabsAt 4 vcol0 pre0
            (mid, vcol2) = SoftWrap.expandTabsAt 4 vcol1 mid0
            (post, _) = SoftWrap.expandTabsAt 4 vcol2 post0
            drawn =
              Ink.spanInk
                width
                [ \left -> Ink.inkT left plain (lead <> pre)
                , \left -> Ink.inkT left selected (if T.null mid then " " else mid)
                , \left -> Ink.inkT left plain post
                ]
          in
            Ink.fitRow plain width drawn

inlineTitle :: Types.NotePopup -> T.Text
inlineTitle np =
  case Types.npPurpose np of
    Types.NoteOn plan ->
      let
        verb = case Types.planVerdict plan of
          Store.Flagged -> "!"
          _ -> "?"
        lineSpan = Types.planSpan plan
      in
        verb <> " " <> case Types.safeIdx (Types.planChoices plan) (Types.planChosen plan) of
          Just (Types.ReplyNote conv) -> "reply to the note on " <> noteRange conv
          Just (Types.ReplyOutdated _) -> "reply to the outdated note"
          Just (Types.JoinNote conv) -> "join \183 the note on " <> noteRange conv <> " grows to " <> grownRange conv lineSpan
          _ -> "new note on " <> spanRange lineSpan
    _ -> popupTitle np

fitAlternatives :: Int -> [T.Text] -> T.Text
fitAlternatives room labels =
  let
    shown n =
      "\8594 " <> T.intercalate " \183 " (take n labels) <> (if n < length labels then " \8230" else "")
    fits n = T.length (shown n) <= room
  in
    case (labels, filter fits (reverse [1 .. length labels])) of
      ([], _) -> ""
      (_, n : _) -> shown n
      (_, []) -> if room >= 3 then "\8594 \8230" else ""

inlineAlternatives :: Types.NotePopup -> [T.Text]
inlineAlternatives np =
  case Types.npPurpose np of
    Types.NoteOn plan ->
      let
        choices = Types.planChoices plan
        chosen = Types.planChosen plan
        later = drop (chosen + 1) choices ++ take chosen choices
        short choice = case choice of
          Types.NewNote -> "new"
          Types.ReplyNote conv -> "reply " <> noteRange conv
          Types.ReplyOutdated _ -> "reply outdated"
          Types.JoinNote conv -> "join " <> noteRange conv
      in
        map short later
    Types.WorkFor wp
      | length (Types.wpChoices wp) > 1 -> [Types.tshow (length (Types.wpChoices wp) - 1) <> " more"]
    _ -> []

spanRange :: Conv.LineSpan -> T.Text
spanRange lineSpan = snd (T.breakOnEnd ":" (Threads.anchorPlace (Conv.OnLines lineSpan)))

noteRange :: Conv.Conversation -> T.Text
noteRange conv =
  case Conv.convAnchor conv of
    Conv.OnLines old -> spanRange old
    anchor -> Threads.anchorPlace anchor

grownRange :: Conv.Conversation -> Conv.LineSpan -> T.Text
grownRange conv lineSpan =
  case Conv.convAnchor conv of
    Conv.OnLines old -> spanRange (Conv.spanUnion old lineSpan)
    _ -> spanRange lineSpan

-- Switching repositories --------------------------------------------------------

remarkWord :: Types.AgentRemark -> T.Text
remarkWord r =
  case r of
    Types.AskRemark -> "ask"
    Types.FlagRemark -> "flag for"

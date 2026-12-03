{-# LANGUAGE OverloadedStrings #-}

module Remax.UI.Action.Threads
  ( cursorConversations
  , lineThreads
  , selectionKeys
  , suggestionFence
  , bandPost
  , enterThread
  , climbInto
  , descendInto
  , moveBand
  , leaveBand
  , Handled (..)
  , replyKey
  , replyToPost
  , askKey
  , flagKey
  , commentKey
  , editKey
  , discardKey
  , takeKey
  , toggleFold
  , reactKey
  , handleReactionKey
  , copyKey
  , resolveKey
  , editPostedKey
  , githubJob
  , pollSoon
  , aimAt
  , retireNotesOn
  , retireNotesInJob
  , openWorkPopup
  , openWorkPopupAt
  , toggleFoldOf
  , toggleFoldAtBand
  , toggleMember
  , switchAction
  , saveWork
  , reloadAndBand
  , bandNewest
  ) where

import Brick qualified as Brick
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Control.Monad.IO.Class qualified as MonadIO
import Control.Monad.State qualified as State
import Data.List qualified as List
import Data.List.NonEmpty qualified as NEL
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Set qualified as Set
import Data.Text qualified as T
import Database.SQLite.Simple qualified as SQLite
import Graphics.Vty qualified as V
import Remax.Clipboard qualified as Clipboard
import Remax.Conversation qualified as Conv
import Remax.DiffModel qualified as DiffModel
import Remax.Git qualified as Git
import Remax.GitHub qualified as GitHub
import Remax.Modal qualified as Modal
import Remax.NoteArchive qualified as NoteArchive
import Remax.PullPoll qualified as PullPoll
import Remax.SoftWrap qualified as SoftWrap
import Remax.Store qualified as Store
import Remax.UI.Core.Anchor qualified as Anchor
import Remax.UI.Core.Jobs qualified as Jobs
import Remax.UI.Core.Markdown qualified as Markdown
import Remax.UI.Core.PullView qualified as PullView
import Remax.UI.Core.Threads qualified as Threads
import Remax.UI.Core.Types qualified as Types
import Remax.UI.Core.View qualified as View
import Remax.UI.Model.Nav qualified as Nav
import Remax.UI.Model.Work qualified as WorkModel
import Remax.Vi qualified as Vi
import Remax.WorkStore qualified as WorkStore
import Remax.Zipper qualified as Z

data Handled = Handled | Unhandled

{- | The conversations the cursor's line belongs to: those drawn under
it, then those whose range it falls inside.
-}
cursorConversations :: Types.St -> [Conv.Conversation]
cursorConversations st =
  case Types.currentFileMay st of
    Nothing -> []
    Just fv ->
      let
        rowIxs = cursorRows fv
        ending = concatMap (Anchor.conversationsAt st fv) rowIxs
        covered = Anchor.coveredRows (T.pack (Types.fvPath fv)) (Types.fvRows fv)
        inside = filter (\c -> any (`Set.member` covered (Conv.convAnchor c)) rowIxs) (Types.stConversations st)
      in
        List.nubBy (\a b -> Conv.convId a == Conv.convId b) (ending ++ inside)

cursorRows :: Types.FileView -> [Int]
cursorRows fv =
  let
    here = cursorRow fv
    removed i = maybe False (Maybe.isNothing . DiffModel.rNewRow) (Types.safeIdx (Types.fvRows fv) i)
  in
    reverse (takeWhile removed [here - 1, here - 2 .. 0]) ++ [here]

cursorRow :: Types.FileView -> Int
cursorRow fv = View.cursorDisplayRow (Types.fvRows fv) (fst (Modal.cursorRC (Types.fvEd fv)))

bandPost :: Types.St -> Maybe (Conv.Conversation, Int, Conv.Post)
bandPost st = do
  band <- Types.currentBand st
  conv <- Conv.conversationFor (Types.bandConv band) (Types.stConversations st)
  post <- Types.safeIdx (Conv.convPosts conv) (Types.bandPost band)
  Just (conv, Types.bandPost band, post)

data LineStops = LineStops
  { aboveLine :: [Types.Band]
  , belowLine :: [Types.Band]
  }

lineStops :: Types.St -> LineStops
lineStops st =
  case Types.currentFileMay st of
    Nothing -> LineStops [] []
    Just fv ->
      let
        here = cursorRow fv
        removed i = maybe False (Maybe.isNothing . DiffModel.rNewRow) (Types.safeIdx (Types.fvRows fv) i)
        stopsAt rows =
          concatMap
            (\c -> map (\i -> Types.Band (Conv.convId c) i False) (Threads.bandIndexes st c))
            (List.nubBy (\a b -> Conv.convId a == Conv.convId b) (concatMap (Anchor.conversationsAt st fv) rows))
      in
        LineStops
          { aboveLine = stopsAt (reverse (takeWhile removed [here - 1, here - 2 .. 0]))
          , belowLine = stopsAt [here]
          }

data ScreenPlace = OnlyScreenLine | FirstScreenLine | InnerScreenLine | LastScreenLine
  deriving (Eq)

screenPlace :: Types.St -> Brick.EventM Types.Name Types.St ScreenPlace
screenPlace st =
  case Types.currentFileMay st of
    Just fv | Types.effectiveScreenLines st -> do
      layout <- Nav.bodyRowLayout st fv
      pure $ case layout of
        SoftWrap.WrappedRows opts _ ->
          let
            ed = Types.fvEd fv
            line = Z.currentLine (Modal.edZipper ed)
            seg = SoftWrap.screenLineOf (SoftWrap.lineLayout opts line) (snd (Modal.cursorRC ed))
          in
            case (SoftWrap.wsScreenRow seg == 0, SoftWrap.wsIsLast seg) of
              (True, True) -> OnlyScreenLine
              (True, False) -> FirstScreenLine
              (False, True) -> LastScreenLine
              (False, False) -> InnerScreenLine
        SoftWrap.LineRows -> OnlyScreenLine
    _ -> pure OnlyScreenLine

onLastScreenLine :: ScreenPlace -> Bool
onLastScreenLine place = place == OnlyScreenLine || place == LastScreenLine

onFirstScreenLine :: ScreenPlace -> Bool
onFirstScreenLine place = place == OnlyScreenLine || place == FirstScreenLine

enterThread :: Brick.EventM Types.Name Types.St Handled
enterThread = do
  st <- State.get
  place <- screenPlace st
  case belowLine (lineStops st) of
    (first : _) | onLastScreenLine place -> do
      State.modify (Types.setBand (Just first))
      pure Handled
    _ -> pure Unhandled

descendInto :: Brick.EventM Types.Name Types.St () -> Brick.EventM Types.Name Types.St ()
descendInto = arriveBy Down

climbInto :: Brick.EventM Types.Name Types.St () -> Brick.EventM Types.Name Types.St ()
climbInto move = do
  st <- State.get
  place <- screenPlace st
  case reverse (aboveLine (lineStops st)) of
    (nearest : _) | onFirstScreenLine place -> State.modify (Types.setBand (Just nearest))
    _ -> if onFirstScreenLine place then arriveBy Up move else move

data Heading = Up | Down
  deriving (Eq)

arriveBy :: Heading -> Brick.EventM Types.Name Types.St () -> Brick.EventM Types.Name Types.St ()
arriveBy heading move = do
  before <- State.gets (fmap cursorRow . Types.currentFileMay)
  move
  st <- State.get
  let
    after = cursorRow <$> Types.currentFileMay st
    arrived = case heading of
      Up -> (<) <$> after <*> before
      Down -> (>) <$> after <*> before
    stops = lineStops st
    facing = case heading of
      Up -> reverse (belowLine stops)
      Down -> aboveLine stops
  Monad.when (arrived == Just True) $
    State.modify (Types.setBand (Maybe.listToMaybe facing))

{- | Step the band by one post in drawing order, through the posts above
the line, the line itself, and the posts below it; past either end the
cursor moves on to the next line in that direction.
-}
moveBand :: Int -> Brick.EventM Types.Name Types.St ()
moveBand d = do
  st <- State.get
  let
    stops = lineStops st
    walk = map Just (aboveLine stops) ++ [Nothing] ++ map Just (belowLine stops)
    here = Types.currentBand st >>= \b -> List.elemIndex (Just b {Types.bandDeleting = False}) walk
  case here of
    Nothing -> leaveBand
    Just i ->
      case Types.safeIdx walk (i + d) of
        Just next | i + d >= 0 -> State.modify (Types.setBand next)
        _ -> do
          leaveBand
          layout <- maybe (pure SoftWrap.LineRows) (Nav.bodyRowLayout st) (Types.currentFileMay st)
          case Types.currentFileMay st of
            Just fv ->
              let
                ed = Types.fvEd fv
                screens = Types.effectiveScreenLines st
                stepDown
                  | screens = \z -> case Z.linesBelow z of
                      _ : _ -> Z.stepLines 1 0 z
                      [] -> z
                  | otherwise = Z.moveDown
                stepUp =
                  case layout of
                    SoftWrap.WrappedRows opts _
                      | screens ->
                          \z -> case Z.linesAbove z of
                            prev : _ ->
                              Z.stepLines
                                (-1)
                                (SoftWrap.wsStart (SoftWrap.screenLineOf (SoftWrap.lineLayout opts prev) maxBound))
                                z
                            [] -> z
                    _ -> Z.moveUp
              in
                if d > 0
                  then descendInto (Nav.setEd (Types.stCurF st) (Modal.plainMove stepDown ed))
                  else arriveBy Up (Nav.setEd (Types.stCurF st) (Modal.plainMove stepUp ed))
            Nothing -> pure ()

leaveBand :: Brick.EventM Types.Name Types.St ()
leaveBand = State.modify (Types.setBand Nothing)

-- | The GitHub threads under the cursor's line, oldest first.
lineThreads :: Types.St -> [Conv.Conversation]
lineThreads st =
  List.sortOn
    Conv.conversationTime
    ( filter
        ( \c -> case Conv.convVenue c of
            Conv.ReviewThread _ _ -> True
            Conv.PullComments -> True
            _ -> False
        )
        (cursorConversations st)
    )

lineThread :: Types.St -> Maybe Conv.Conversation
lineThread = Maybe.listToMaybe . lineThreads

repliedAuthor :: Conv.Conversation -> Maybe Conv.Post -> T.Text
repliedAuthor conv post =
  let
    isPosted p = case Conv.postState p of
      Conv.Posted {} -> True
      _ -> False
    posted = filter isPosted (Conv.convPosts conv)
    fallback = case reverse posted of
      (p : _) -> Threads.authorName (Conv.postAuthor p)
      [] -> "the thread"
  in
    maybe fallback (Threads.authorName . Conv.postAuthor) post

replyKey :: Brick.EventM Types.Name Types.St Handled
replyKey = do
  st <- State.get
  case bandPost st of
    Just (conv, _, post) -> replyToPost conv post
    Nothing ->
      case lineThreads st of
        [] -> pure Unhandled
        threads@(conv : _) -> do
          handled <- openWorkPopup conv (Types.ReplyTo (Conv.convTarget conv) (repliedAuthor conv Nothing)) ""
          offerThreads threads
          pure handled

replyToPost :: Conv.Conversation -> Conv.Post -> Brick.EventM Types.Name Types.St Handled
replyToPost conv post =
  case Conv.postState post of
    Conv.Posted cid _ _ ->
      case Conv.convVenue conv of
        Conv.ReviewThread {} -> openWorkPopup conv (Types.ReplyTo (Conv.convTarget conv) (repliedAuthor conv (Just post))) ""
        _ -> quoteReply conv cid post
    Conv.Local _ ->
      case Conv.convVenue conv of
        Conv.LocalOnly _ -> openWorkPopup conv (Types.AnswerNote (Conv.convTarget conv)) ""
        _ -> openWorkPopup conv (Types.ReplyTo (Conv.convTarget conv) (repliedAuthor conv Nothing)) ""
    _ -> pure Handled

offerThreads :: [Conv.Conversation] -> Brick.EventM Types.Name Types.St ()
offerThreads threads =
  Monad.when (length threads > 1) $
    State.modify $ \s ->
      s
        { Types.stNotePopup =
            fmap
              ( \np -> case Types.npPurpose np of
                  Types.WorkFor wp -> np {Types.npPurpose = Types.WorkFor wp {Types.wpChoices = threads, Types.wpChosen = 0}}
                  _ -> np
              )
              (Types.stNotePopup s)
        }

-- | Point a reply popup at another of the threads under its line.
aimAt :: Types.WorkPopup -> Conv.Conversation -> Types.WorkPopup
aimAt wp conv =
  wp
    { Types.wpConv = Just (Conv.convId conv)
    , Types.wpAction = case Types.wpAction wp of
        Types.ReplyTo _ _ -> Types.ReplyTo (Conv.convTarget conv) (repliedAuthor conv Nothing)
        Types.AskOn r _ -> Types.AskOn r (Conv.convTarget conv)
        other -> other
    }

quoteReply :: Conv.Conversation -> Store.CommentId -> Conv.Post -> Brick.EventM Types.Name Types.St Handled
quoteReply conv cid post =
  let
    quoted = T.unlines (map ("> " <>) (T.lines (Conv.markdownText (Conv.postBody post)))) <> "\n"
  in
    openWorkPopup conv (Types.ReplyTo (Conv.OnComment cid) (Threads.authorName (Conv.postAuthor post))) quoted

askKey :: Brick.EventM Types.Name Types.St Handled
askKey = remarkKey Types.AskRemark

flagKey :: Brick.EventM Types.Name Types.St Handled
flagKey = do
  st <- State.get
  if Types.flagRule st == Types.FlagsRefused
    then do
      Types.setMsg "read-only: @ drafts a comment"
      pure Handled
    else remarkKey Types.FlagRemark

remarkKey :: Types.AgentRemark -> Brick.EventM Types.Name Types.St Handled
remarkKey remark = do
  st <- State.get
  case bandPost st of
    Just (conv, _, _) -> openWorkPopup conv (Types.AskOn remark (Conv.convTarget conv)) ""
    Nothing ->
      case lineThreads st of
        [] -> pure Unhandled
        threads@(conv : _) -> do
          handled <- openWorkPopup conv (Types.AskOn remark (Conv.convTarget conv)) ""
          offerThreads threads
          pure handled

-- | @: a new comment on the selection or the cursor's line.
commentKey :: Brick.EventM Types.Name Types.St Handled
commentKey = do
  st <- State.get
  case Types.currentFileMay st of
    Nothing -> pure Unhandled
    Just fv ->
      case selectionSpan st fv of
        Nothing -> do
          Types.setMsg "nothing to comment on here"
          pure Handled
        Just lineSpan ->
          openWorkPopupAt (Threads.anchorPlace (Conv.OnLines lineSpan) <> declOf fv) Nothing (Types.CommentOn (Conv.OnLines lineSpan)) ""

suggestionFence :: Conv.LineSpan -> T.Text
suggestionFence lineSpan =
  "```suggestion\n" <> T.unlines (map (T.drop 1) (filter (not . T.isPrefixOf "-") (map Conv.slText (NEL.toList (Conv.spanLines lineSpan))))) <> "```\n"

{- | The lines a comment covers: the selection, else the cursor's line,
as content keys with the text and number they have now.
-}
selectionSpan :: Types.St -> Types.FileView -> Maybe Conv.LineSpan
selectionSpan st fv = Anchor.lineSpanFor st fv (selectionKeys fv)

selectionKeys :: Types.FileView -> [T.Text]
selectionKeys fv =
  let
    ed = Types.fvEd fv
    (lo, hi) = case View.activeSelectionRows ed of
      Just (a, b) -> (a, b)
      Nothing -> let r = fst (Modal.cursorRC ed) in (r, r)
  in
    map (\(k, _, _) -> k) (Nav.selectedChanges True fv lo hi)

declOf :: Types.FileView -> T.Text
declOf fv =
  case View.declAt (Modal.bufferLines (Types.fvEd fv)) (fst (Modal.cursorRC (Types.fvEd fv))) of
    Just d -> " \183 " <> View.declName d
    Nothing -> ""

editKey :: Brick.EventM Types.Name Types.St Handled
editKey = do
  st <- State.get
  case bandPost st of
    Just (conv, _, post)
      | Conv.Draft <- Conv.postState post
      , Just wid <- Conv.postWork post ->
          openWorkPopup conv (Types.EditPending wid (originOf conv post)) (Conv.markdownText (Conv.postBody post))
    Just (conv, _, post)
      | Threads.editableNote post
      , Just wid <- Conv.postWork post ->
          openWorkPopup conv (Types.EditNote wid) (Conv.markdownText (Conv.postBody post))
    _ -> editPostedKey

originOf :: Conv.Conversation -> Conv.Post -> Types.WorkOrigin
originOf conv post =
  case Conv.convVenue conv of
    Conv.ReviewThread Nothing _ -> Types.CommentOrigin
    Conv.PullComments | Maybe.isNothing (Conv.postAnswers post) -> Types.CommentOrigin
    _ -> Types.ReplyOrigin (repliedAuthor conv Nothing)

discardKey :: Brick.EventM Types.Name Types.St Handled
discardKey = do
  st <- State.get
  case bandPost st of
    Just (conv, _, post)
      | Just wid <- Conv.postWork post ->
          let
            stranded = Conv.strandedBy conv post
            dropping msg = confirmDrop (dropPrompt (length stranded) post) (dropWork (wid : stranded) msg)
          in
            case Conv.postState post of
              Conv.Draft -> dropping "discarded"
              Conv.Proposal _ _ -> dropping "proposal dropped"
              Conv.Local _
                | Threads.editableNote post ->
                    confirmDrop (Just "delete your note? y / n") (dropWork [wid] "note deleted")
              _ -> pure Unhandled
    _ -> pure Unhandled

confirmDrop :: Maybe T.Text -> Brick.EventM Types.Name Types.St () -> Brick.EventM Types.Name Types.St Handled
confirmDrop prompt act = do
  case prompt of
    Nothing -> act
    Just question -> State.modify (\s -> s {Types.stConfirm = Just (Types.Confirm question act)})
  pure Handled

dropPrompt :: Int -> Conv.Post -> Maybe T.Text
dropPrompt stranded post =
  let
    typed = not (T.null (T.strip (Conv.markdownText (Conv.postBody post))))
    withLocals n = " and its " <> Types.tshow n <> (if n == 1 then " local post" else " local posts") <> "? y / n"
  in
    case (stranded, Conv.postState post) of
      (0, Conv.Draft) | typed -> Just "discard the text you typed? y / n"
      (0, _) -> Nothing
      (n, Conv.Draft) -> Just ("discard the comment" <> withLocals n)
      (n, _) -> Just ("drop the proposal" <> withLocals n)

dropWork :: [Conv.WorkId] -> T.Text -> Brick.EventM Types.Name Types.St ()
dropWork wids msg = do
  st <- State.get
  MonadIO.liftIO (WorkStore.discardAll (Types.stConn st) wids)
  leaveBand
  WorkModel.reloadWork
  Types.setMsg msg

takeKey :: Brick.EventM Types.Name Types.St Handled
takeKey = do
  st <- State.get
  case bandPost st of
    Just (conv, _, post)
      | Conv.Proposal _ _ <- Conv.postState post
      , Just wid <- Conv.postWork post ->
          openWorkPopup conv (Types.TakeProposal wid (Conv.convTarget conv) (repliedAuthor conv Nothing)) (Conv.markdownText (Conv.postBody post))
    Just (_, _, post)
      | Threads.editableNote post -> do
          Types.setMsg "your note \183 e edits it, r replies, dd deletes it"
          pure Handled
    _ -> pure Unhandled

toggleFold :: Brick.EventM Types.Name Types.St ()
toggleFold = do
  st <- State.get
  let
    folding = filter Threads.onGitHub (cursorConversations st)
  case cursorConversations st of
    [] -> Types.setMsg "nothing folds here"
    _
      | null folding -> Types.setMsg "only a thread on GitHub folds"
      | otherwise -> mapM_ toggleFoldOf folding

toggleFoldOf :: Conv.Conversation -> Brick.EventM Types.Name Types.St ()
toggleFoldOf conv =
  case Conv.convVenue conv of
    Conv.ReviewThread (Just tid) _ ->
      State.modify $ \s ->
        let
          flipped = s {Types.stFoldFlipped = toggleMember tid (Types.stFoldFlipped s)}
        in
          if Threads.isFolded s conv then flipped else Types.setBand (bandOnThread conv s) flipped
    _ -> Types.setMsg "only a thread on GitHub folds"

toggleFoldAtBand :: Brick.EventM Types.Name Types.St ()
toggleFoldAtBand = do
  st <- State.get
  case bandPost st of
    Just (conv, _, _)
      | Threads.isFolded st conv -> toggleFoldOf conv
    Just (conv, i, post)
      | Markdown.hasDetails (Conv.postBody post) ->
          State.modify (\s -> s {Types.stOpenDetails = toggleMember (Conv.convId conv, i) (Types.stOpenDetails s)})
      | otherwise -> toggleFoldOf conv
    Nothing -> toggleFold

toggleMember :: Ord a => a -> Set.Set a -> Set.Set a
toggleMember x xs = if Set.member x xs then Set.delete x xs else Set.insert x xs

openWorkPopup :: Conv.Conversation -> Types.WorkAction -> T.Text -> Brick.EventM Types.Name Types.St Handled
openWorkPopup conv action initial = do
  st <- State.get
  let
    place = Threads.anchorPlace (Conv.convAnchor conv) <> maybe "" declOf (Types.currentFileMay st)
  openWorkPopupAt place (Just (Conv.convId conv)) action initial

openWorkPopupAt :: T.Text -> Maybe Conv.ConversationId -> Types.WorkAction -> T.Text -> Brick.EventM Types.Name Types.St Handled
openWorkPopupAt place cid action initial = do
  let
    ls = if T.null initial then [""] else T.lines initial
    lastRow = length ls - 1
    lastCol = maybe 0 T.length (Maybe.listToMaybe (reverse ls))
    ed0 = Modal.newEdState lastRow ls
    ed1 = ed0 {Modal.edZipper = Z.moveCursor (lastRow, lastCol) (Modal.edZipper ed0), Modal.edMode = Modal.Insert}
    popup =
      Types.WorkPopup
        { Types.wpAction = action
        , Types.wpConv = cid
        , Types.wpPlace = place
        , Types.wpOpenedWith = initial
        , Types.wpChoices = []
        , Types.wpChosen = 0
        , Types.wpReturnToSubmit = False
        , Types.wpLog = Types.FoldedLog
        }
  State.modify (\s -> s {Types.stNotePopup = Just (Types.NotePopup ed1 (Types.WorkFor popup)), Types.stVi = Vi.viIdle})
  Brick.vScrollToEnd (Brick.viewportScroll Types.PopupLogVP)
  pure Handled

{- | In the popup, ? turns a reply into a question for the agent and r
turns the question back into a reply.
-}
switchAction :: Types.WorkPopup -> Types.WorkAction -> Brick.EventM Types.Name Types.St ()
switchAction wp action =
  State.modify $ \s ->
    s
      { Types.stNotePopup =
          fmap (\np -> np {Types.npPurpose = Types.WorkFor wp {Types.wpAction = action}}) (Types.stNotePopup s)
      }

saveWork :: Types.WorkPopup -> T.Text -> Brick.EventM Types.Name Types.St ()
saveWork wp text = do
  st <- State.get
  let
    conn = Types.stConn st
    scope = WorkModel.scopeOf st
    body = Conv.Markdown text
  if T.null text
    then Types.setMsg "nothing written \8212 dd discards a pending post"
    else case Types.wpAction wp of
      Types.ReplyTo target author -> do
        Monad.void (MonadIO.liftIO (WorkStore.addPending conn scope target Conv.Viewer body))
        reloadAndBand (Types.wpConv wp)
        Types.setMsg ("reply to " <> author <> " waits for :submit")
      Types.AskOn remark target ->
        saveAside wp target body (case remark of Types.FlagRemark -> "flagged for the agent"; Types.AskRemark -> "asked the agent")
      Types.AnswerNote target -> saveAside wp target body "replied to the agent"
      Types.CommentOn anchor -> do
        lid <- MonadIO.liftIO (WorkStore.newLocalId (Types.repoText st) (anchorKeys anchor))
        Monad.void (MonadIO.liftIO (WorkStore.addPending conn scope (Conv.NewThread lid anchor) Conv.Viewer body))
        reloadAndBand (Just (Conv.NoteConversation lid))
        Types.setMsg ("comment on " <> Threads.anchorPlace anchor <> " waits for :submit")
      Types.EditPending wid _ -> do
        MonadIO.liftIO (WorkStore.editWork conn wid body)
        reloadAndBand (Types.wpConv wp)
        Types.setMsg "edited \183 still waits for :submit"
      Types.EditNote wid -> do
        MonadIO.liftIO (WorkStore.editWork conn wid body)
        reloadAndBand (Types.wpConv wp)
        Types.setMsg "note edited"
      Types.TakeProposal wid target author -> do
        MonadIO.liftIO (WorkStore.takeProposal conn scope target wid body)
        reloadAndBand (Types.wpConv wp)
        Types.setMsg ("taken as your " <> Threads.takenAs target author <> " \183 waits for :submit")
      Types.EditPosted kind cid ->
        case pullOf st of
          Just pr -> githubJob "editing the comment" (GitHub.editComment (Types.stRoot st) (Git.prRepo pr) kind cid text) "edited on GitHub"
          Nothing -> Types.setMsg "no pull request open"

saveAside :: Types.WorkPopup -> Conv.Target -> Conv.Markdown -> T.Text -> Brick.EventM Types.Name Types.St ()
saveAside wp target body said = do
  st <- State.get
  Monad.void (MonadIO.liftIO (WorkStore.addAside (Types.stConn st) (WorkModel.scopeOf st) target Conv.Viewer body))
  reloadAndBand (Types.wpConv wp)
  Types.setMsg said

-- GitHub writes --------------------------------------------------------

{- | Run a call that writes to GitHub off the event loop, then say how it
went and ask the poll to read the result back soon.
-}
githubJob :: T.Text -> IO (Either GitHub.GhFailure ()) -> T.Text -> Brick.EventM Types.Name Types.St ()
githubJob label work done = do
  st <- State.get
  let
    epoch = Types.stEpoch st
  Jobs.startJob label work $ \outcome -> do
    latest <- State.get
    Monad.when (Types.stEpoch latest == epoch) $
      case outcome of
        Left err -> Jobs.jobFailed label err
        Right (Left failure) -> Types.setMsg ("! " <> GitHub.failureText failure)
        Right (Right ()) -> do
          Types.setMsg done
          pollSoon

pollSoon :: Brick.EventM Types.Name Types.St ()
pollSoon = State.modify (\s -> s {Types.stPullPoll = (Types.stPullPoll s) {Types.ppStarted = 0}})

pullOf :: Types.St -> Maybe Git.PullRequest
pullOf st =
  case Git.subjectOf (Types.stMode st) of
    Git.Pull pr _ -> Just pr
    _ -> Nothing

commentKindOf :: Conv.Venue -> GitHub.CommentKind
commentKindOf venue =
  case venue of
    Conv.PullComments -> GitHub.IssueCommentKind
    Conv.ReviewSummary _ _ -> GitHub.IssueCommentKind
    _ -> GitHub.ReviewCommentKind

reactKey :: Brick.EventM Types.Name Types.St Handled
reactKey = do
  st <- State.get
  case Types.stPullView st >>= Types.pvStop of
    Just Types.DescriptionStop -> reactToDescription st
    _ -> reactToPost st

reactToPost :: Types.St -> Brick.EventM Types.Name Types.St Handled
reactToPost st =
  case bandPost st of
    Just (conv, _, _)
      | Conv.ReviewSummary {} <- Conv.convVenue conv -> do
          Types.setMsg "GitHub takes no reactions on a review summary"
          pure Handled
    Just (conv, _, post)
      | Conv.Posted cid _ _ <- Conv.postState post -> do
          State.modify $ \s ->
            s
              { Types.stReacting =
                  Just
                    Types.ReactionPicker
                      { Types.rkSubject = GitHub.CommentReactions (commentKindOf (Conv.convVenue conv)) cid
                      , Types.rkOwner = Threads.possessive (Conv.postAuthor post) <> " comment"
                      , Types.rkReactions = Conv.postReactions post
                      , Types.rkPreview = Markdown.firstLine (Conv.postBody post)
                      }
              }
          pure Handled
    _ -> pure Unhandled

reactToDescription :: Types.St -> Brick.EventM Types.Name Types.St Handled
reactToDescription st =
  case Types.ppSnapshot (Types.stPullPoll st) of
    Nothing -> pure Unhandled
    Just snap -> do
      let
        h = PullPoll.snapshotHead snap
        author = PullView.gitHubAuthor snap (PullPoll.pullHeadAuthor h)
      State.modify $ \s ->
        s
          { Types.stReacting =
              Just
                Types.ReactionPicker
                  { Types.rkSubject = GitHub.PullReactions (PullPoll.snapshotPull snap)
                  , Types.rkOwner = Threads.possessive author <> " description"
                  , Types.rkReactions = PullPoll.snapshotReactions snap
                  , Types.rkPreview = PullPoll.pullHeadTitle h
                  }
          }
      pure Handled

handleReactionKey :: V.Event -> Types.ReactionPicker -> Brick.EventM Types.Name Types.St ()
handleReactionKey ev picker = do
  State.modify (\s -> s {Types.stReacting = Nothing})
  st <- State.get
  let
    chosen = case ev of
      V.EvKey (V.KChar c) [] | c >= '1' && c <= '8' -> Types.safeIdx Conv.allReactions (fromEnum c - fromEnum '1')
      _ -> Nothing
  case (chosen, pullOf st) of
    (Just reaction, Just pr) -> do
      let
        repo = Git.prRepo pr
        subject = Types.rkSubject picker
        mine = any (\c -> Conv.rcReaction c == reaction && Conv.rcMine c) (Types.rkReactions picker)
        viewer = Types.ppSnapshot (Types.stPullPoll st) >>= Conv.remoteViewer . PullPoll.snapshotRemote
      case (mine, viewer) of
        (True, Just login) ->
          githubJob "removing the reaction" (GitHub.removeReaction (Types.stRoot st) repo subject login reaction) "reaction removed"
        (True, Nothing) -> Types.setMsg "who you are on GitHub is still loading"
        (False, _) ->
          githubJob "reacting" (GitHub.addReaction (Types.stRoot st) repo subject reaction) ("reacted " <> Conv.reactionGlyph reaction)
    (Just _, Nothing) -> Types.setMsg "no pull request open"
    (Nothing, _) -> pure ()

copyKey :: Brick.EventM Types.Name Types.St Handled
copyKey = do
  st <- State.get
  case bandPost st of
    Just (_, _, post)
      | Just url <- Conv.postUrl post -> do
          vty <- Brick.getVtyHandle
          ok <- MonadIO.liftIO (Clipboard.writeClipboard (Types.stClip st) (V.outputByteBuffer (V.outputIface vty)) url)
          State.modify (\s -> s {Types.stKill = url, Types.stClipSent = if ok then url else Types.stClipSent s})
          Types.setMsg (if ok then "copied " <> url else "no clipboard helper here \8212 the link is in the yank slot")
          pure Handled
    _ -> pure Unhandled

-- | Resolve or unresolve the selected post's thread, or the thread under the line.
resolveKey :: Brick.EventM Types.Name Types.St Handled
resolveKey = do
  st <- State.get
  let
    conv = fmap (\(c, _, _) -> c) (bandPost st)
  case conv of
    Just c -> resolveConversation c
    Nothing ->
      case lineThread st of
        Just c -> resolveConversation c
        Nothing -> pure Unhandled

resolveConversation :: Conv.Conversation -> Brick.EventM Types.Name Types.St Handled
resolveConversation conv = do
  st <- State.get
  case Conv.convVenue conv of
    Conv.ReviewThread (Just tid) Store.Unresolved -> do
      keepBandOnThread conv
      githubJob "resolving the thread" (GitHub.setThreadResolution (Types.stRoot st) Store.Resolved tid) "resolved on GitHub"
      pure Handled
    Conv.ReviewThread (Just tid) Store.Resolved -> do
      keepBandOnThread conv
      githubJob "unresolving the thread" (GitHub.setThreadResolution (Types.stRoot st) Store.Unresolved tid) "unresolved on GitHub"
      pure Handled
    _ -> pure Unhandled

keepBandOnThread :: Conv.Conversation -> Brick.EventM Types.Name Types.St ()
keepBandOnThread conv = State.modify (\s -> Types.setBand (bandOnThread conv s) s)

bandOnThread :: Conv.Conversation -> Types.St -> Maybe Types.Band
bandOnThread conv st = Types.Band (Conv.convId conv) 0 False <$ Types.stPullView st

editPostedKey :: Brick.EventM Types.Name Types.St Handled
editPostedKey = do
  st <- State.get
  case bandPost st of
    Just (conv, _, post)
      | Conv.ReviewSummary {} <- Conv.convVenue conv
      , Conv.postAuthor post == Conv.Viewer -> do
          Types.setMsg "edit the review summary on GitHub"
          pure Handled
    Just (conv, _, post)
      | Conv.Posted cid _ _ <- Conv.postState post
      , Conv.postAuthor post == Conv.Viewer ->
          openWorkPopup conv (Types.EditPosted (commentKindOf (Conv.convVenue conv)) cid) (Conv.markdownText (Conv.postBody post))
    _ -> pure Unhandled

data NoteRetirement = NoteRetirement
  { nrReason :: NoteArchive.RetiredReason
  , nrKeys :: [Store.LineKey]
  , nrOutdated :: [Conv.LocalId]
  , nrThreads :: [Store.RemoteThreadId]
  }

planRetirement :: NoteArchive.RetiredReason -> [Types.FileView] -> [Store.LineKey] -> Types.St -> NoteRetirement
planRetirement reason files keys st =
  let
    keyTexts = Set.fromList (map Store.lineKeyToText keys)
    outdatedIn fv =
      let
        rowIxs = Maybe.mapMaybe (\(i, r) -> if maybe False (`Set.member` keyTexts) (DiffModel.rKey r) then Just i else Nothing) (zip [0 ..] (Types.fvRows fv))
        drawn = Anchor.conversationsIn st (concatMap (\i -> Map.findWithDefault [] i (Types.fvThreads fv)) rowIxs)
      in
        Maybe.mapMaybe (\c -> if Map.member (Conv.convId c) (Types.stOutdated st) then Conv.targetLocalId (Conv.convTarget c) else Nothing) drawn
    threadsIn fv =
      let
        path = T.pack (Types.fvPath fv)
        keyIxs = Maybe.mapMaybe (\(i, r) -> if any (`Set.member` keyTexts) (Maybe.catMaybes [DiffModel.rKey r, DiffModel.rRemarkKey r]) then Just i else Nothing) (zip [0 ..] (Types.fvRows fv))
        covered = Anchor.coveredRows path (Types.fvRows fv)
        covers c = any (`Set.member` covered (Conv.convAnchor c)) keyIxs
        threadId c = case Conv.convVenue c of
          Conv.ReviewThread (Just tid) _ | covers c -> Just tid
          _ -> Nothing
      in
        Maybe.mapMaybe threadId (Types.stConversations st)
  in
    NoteRetirement
      { nrReason = reason
      , nrKeys = keys
      , nrOutdated = List.nub (concatMap outdatedIn files)
      , nrThreads = List.nub (concatMap threadsIn files)
      }

runRetirement :: SQLite.Connection -> NoteArchive.Retention -> T.Text -> NoteRetirement -> IO ()
runRetirement conn retention repo plan = do
  WorkStore.retireNotesOn conn retention (nrReason plan) repo (nrKeys plan)
  WorkStore.retireNotes conn retention repo (nrOutdated plan)
  WorkStore.retireAsides conn repo (nrThreads plan)

{- | Accepting lines retires the notes written on them, the outdated
notes drawn under them, and the talk with the agent on GitHub threads
over them.
-}
retireNotesOn :: NoteArchive.RetiredReason -> [Types.FileView] -> [Store.LineKey] -> Brick.EventM Types.Name Types.St ()
retireNotesOn reason files keys = do
  st <- State.get
  MonadIO.liftIO (runRetirement (Types.stConn st) (Types.noteRetention st) (Types.repoText st) (planRetirement reason files keys st))
  WorkModel.reloadWork

{- | The same off the event loop, on a connection of its own, for accepting
every file under a path.
-}
retireNotesInJob :: NoteArchive.RetiredReason -> [Types.FileView] -> [Store.LineKey] -> Brick.EventM Types.Name Types.St ()
retireNotesInJob reason files keys = do
  st <- State.get
  let
    plan = planRetirement reason files keys st
    retention = Types.noteRetention st
    repo = Types.repoText st
    epoch = Types.stEpoch st
    work = Exception.bracket Store.openStore SQLite.close (\conn -> runRetirement conn retention repo plan)
  Jobs.startJob "retiring notes" work $ \outcome -> do
    latest <- State.get
    Monad.when (Types.stEpoch latest == epoch) $
      case outcome of
        Left err -> Jobs.jobFailed "retiring notes" err
        Right () -> WorkModel.reloadWork

anchorKeys :: Conv.Anchor -> [Store.LineKey]
anchorKeys anchor =
  case anchor of
    Conv.OnLines lineSpan -> Conv.spanKeys lineSpan
    _ -> []

{- | After a write, read the work back and land the band on the newest
post of the conversation it went to.
-}
reloadAndBand :: Maybe Conv.ConversationId -> Brick.EventM Types.Name Types.St ()
reloadAndBand cid = do
  WorkModel.reloadWork
  maybe leaveBand bandNewest cid

bandNewest :: Conv.ConversationId -> Brick.EventM Types.Name Types.St ()
bandNewest cid = do
  st <- State.get
  let
    newest = do
      conv <- Conv.conversationFor cid (Types.stConversations st)
      i <- Maybe.listToMaybe (reverse (Threads.bandIndexes st conv))
      Just (Types.Band cid i False)
  State.modify (Types.setBand newest)

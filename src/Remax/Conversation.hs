{-# LANGUAGE OverloadedStrings #-}

module Remax.Conversation
  ( module Export
  , remoteAuthor
  , Markdown (..)
  , Side (..)
  , sideText
  , parseSide
  , CommitSha (..)
  , BlobSha (..)
  , ContextLine (..)
  , SpanLine (..)
  , LineSpan (..)
  , spanKeys
  , Position (..)
  , Outdated (..)
  , Anchor (..)
  , LocalId (..)
  , WorkId (..)
  , Target (..)
  , targetLocalId
  , Work (..)
  , workBody
  , OwnWork (..)
  , emptyWork
  , Reaction (..)
  , reactionText
  , parseReaction
  , reactionGlyph
  , allReactions
  , ReactionCount (..)
  , Reactions
  , RemoteComment (..)
  , RemoteThread (..)
  , threadAnchor
  , RemotePullComment (..)
  , RemoteReview (..)
  , Remote (..)
  , emptyRemote
  , PostState (..)
  , Post (..)
  , isLocalPost
  , isUnsent
  , strandedBy
  , strandedIn
  , newestPost
  , Venue (..)
  , ConversationId (..)
  , conversationIdText
  , parseConversationId
  , Conversation (..)
  , conversations
  , conversationFor
  , conversationTime
  , spanUnion
  , contextRadius
  , extractContext
  , JoinedSpan (..)
  , joinedContext
  , comment
  , reply
  , ask
  , edit
  , rewrite
  , discard
  , take
  , newest
  , workOf
  , pendingOf
  ) where

import Prelude hiding (take)

import Data.List qualified as List
import Data.List.NonEmpty qualified as NEL
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Ord qualified as Ord
import Data.Text qualified as T
import Remax.Author as Export
import Remax.Store qualified as Store

remoteAuthor :: Maybe Login -> Login -> Author
remoteAuthor viewer login = if viewer == Just login then Viewer else Person login

newtype Markdown = Markdown {markdownText :: T.Text}
  deriving (Eq, Ord, Show)

data Side = BaseSide | HeadSide
  deriving (Eq, Ord, Show)

sideText :: Side -> T.Text
sideText s =
  case s of
    BaseSide -> "base"
    HeadSide -> "head"

parseSide :: T.Text -> Side
parseSide t = if t == "base" then BaseSide else HeadSide

newtype CommitSha = CommitSha {commitShaToText :: T.Text}
  deriving (Eq, Ord, Show)

newtype BlobSha = BlobSha {blobShaToText :: T.Text}
  deriving (Eq, Ord, Show)

data ContextLine = ContextLine
  { clLineNo :: Int
  , clText :: T.Text
  }
  deriving (Eq, Ord, Show)

data SpanLine = SpanLine
  { slKey :: Store.LineKey
  , slLineNo :: Int
  , slText :: T.Text
  }
  deriving (Eq, Ord, Show)

data LineSpan = LineSpan
  { spanPath :: T.Text
  , spanSide :: Side
  , spanLines :: NEL.NonEmpty SpanLine
  , spanAt :: Maybe CommitSha
  , spanBlob :: Maybe BlobSha
  }
  deriving (Eq, Ord, Show)

spanKeys :: LineSpan -> [Store.LineKey]
spanKeys = map slKey . NEL.toList . spanLines

data Position = Position
  { posPath :: T.Text
  , posSide :: Side
  , posLine :: Int
  , posStartLine :: Maybe Int
  }
  deriving (Eq, Ord, Show)

data Outdated = Outdated
  { outPath :: T.Text
  , outSide :: Side
  , outLine :: Int
  , outStartLine :: Maybe Int
  , outCommit :: CommitSha
  , outDiffHunk :: T.Text
  }
  deriving (Eq, Ord, Show)

data Anchor
  = OnLines LineSpan
  | OnPosition Position
  | OnOutdated Outdated
  | OnPull
  deriving (Eq, Ord, Show)

newtype LocalId = LocalId {localIdToText :: T.Text}
  deriving (Eq, Ord, Show)

data WorkId
  = StoredWork Int
  | LegacyPost T.Text Int
  deriving (Eq, Ord, Show)

data Target
  = OnThread Store.RemoteThreadId
  | OnComment Store.CommentId
  | NewThread LocalId Anchor
  | OnLinesOnly LocalId LineSpan Store.Verdict
  deriving (Eq, Ord, Show)

targetLocalId :: Target -> Maybe LocalId
targetLocalId t =
  case t of
    NewThread lid _ -> Just lid
    OnLinesOnly lid _ _ -> Just lid
    _ -> Nothing

data Work
  = Proposed AgentName Markdown T.Text
  | Pending Author Markdown
  | Aside Author Markdown T.Text
  | Edit Store.CommentId Markdown
  deriving (Eq, Ord, Show)

workBody :: Work -> Markdown
workBody w =
  case w of
    Proposed _ b _ -> b
    Pending _ b -> b
    Aside _ b _ -> b
    Edit _ b -> b

data OwnWork = OwnWork
  { workItems :: Map.Map Target [(WorkId, Work)]
  , workVerdicts :: Map.Map Store.LineKey Store.Verdict
  , workSubmitted :: Map.Map LocalId Store.CommentId
  }
  deriving (Eq, Show)

emptyWork :: OwnWork
emptyWork = OwnWork {workItems = Map.empty, workVerdicts = Map.empty, workSubmitted = Map.empty}

data Reaction = ThumbsUp | ThumbsDown | Laugh | Confused | Heart | Hooray | Rocket | Eyes
  deriving (Eq, Ord, Show, Enum, Bounded)

allReactions :: [Reaction]
allReactions = [minBound .. maxBound]

reactionText :: Reaction -> T.Text
reactionText r =
  case r of
    ThumbsUp -> "+1"
    ThumbsDown -> "-1"
    Laugh -> "laugh"
    Confused -> "confused"
    Heart -> "heart"
    Hooray -> "hooray"
    Rocket -> "rocket"
    Eyes -> "eyes"

parseReaction :: T.Text -> Maybe Reaction
parseReaction t = List.find ((== T.toLower t) . reactionText) allReactions

reactionGlyph :: Reaction -> T.Text
reactionGlyph r =
  case r of
    ThumbsUp -> "\128077"
    ThumbsDown -> "\128078"
    Laugh -> "\128516"
    Confused -> "\128533"
    Heart -> "\10084"
    Hooray -> "\127881"
    Rocket -> "\128640"
    Eyes -> "\128064"

data ReactionCount = ReactionCount
  { rcReaction :: Reaction
  , rcCount :: Int
  , rcMine :: Bool
  }
  deriving (Eq, Ord, Show)

type Reactions = [ReactionCount]

data RemoteComment = RemoteComment
  { remoteCommentId :: Store.CommentId
  , remoteCommentAuthor :: Login
  , remoteCommentBody :: Markdown
  , remoteCommentCreatedAt :: T.Text
  , remoteCommentUpdatedAt :: T.Text
  , remoteCommentReview :: Maybe Store.ReviewId
  , remoteCommentUrl :: T.Text
  , remoteCommentReactions :: Reactions
  , remoteCommentDiffHunk :: T.Text
  }
  deriving (Eq, Ord, Show)

data RemoteThread = RemoteThread
  { remoteThreadId :: Store.RemoteThreadId
  , remoteThreadWhere :: Either Outdated Position
  , remoteThreadResolution :: Store.Resolution
  , remoteThreadComments :: NEL.NonEmpty RemoteComment
  }
  deriving (Eq, Show)

threadAnchor :: RemoteThread -> Anchor
threadAnchor t = either OnOutdated OnPosition (remoteThreadWhere t)

data RemotePullComment = RemotePullComment
  { pullCommentId :: Store.CommentId
  , pullCommentAuthor :: Login
  , pullCommentBody :: Markdown
  , pullCommentCreatedAt :: T.Text
  , pullCommentUpdatedAt :: T.Text
  , pullCommentUrl :: T.Text
  , pullCommentReactions :: Reactions
  }
  deriving (Eq, Ord, Show)

data RemoteReview = RemoteReview
  { remoteReviewId :: Store.ReviewId
  , remoteReviewAuthor :: Login
  , remoteReviewState :: T.Text
  , remoteReviewCommit :: T.Text
  , remoteReviewSubmittedAt :: T.Text
  , remoteReviewBody :: Markdown
  , remoteReviewUrl :: T.Text
  }
  deriving (Eq, Ord, Show)

data Remote = Remote
  { remoteViewer :: Maybe Login
  , remoteThreads :: [RemoteThread]
  , remoteComments :: [RemotePullComment]
  , remoteReviews :: [RemoteReview]
  }
  deriving (Eq, Show)

emptyRemote :: Remote
emptyRemote = Remote {remoteViewer = Nothing, remoteThreads = [], remoteComments = [], remoteReviews = []}

data PostState
  = Proposal AgentName T.Text
  | Draft
  | Posted Store.CommentId T.Text (Maybe T.Text)
  | Local T.Text
  deriving (Eq, Ord, Show)

data Post = Post
  { postAuthor :: Author
  , postBody :: Markdown
  , postState :: PostState
  , postReactions :: Reactions
  , postWork :: Maybe WorkId
  , postUrl :: Maybe T.Text
  , postAnswers :: Maybe Store.CommentId
  }
  deriving (Eq, Ord, Show)

isLocalPost :: Post -> Bool
isLocalPost p =
  case postState p of
    Local _ -> True
    _ -> False

isUnsent :: Post -> Bool
isUnsent p =
  case postState p of
    Draft -> True
    Proposal _ _ -> True
    _ -> False

strandedBy :: Conversation -> Post -> [WorkId]
strandedBy conv = strandedIn (convTarget conv) (convPosts conv)

strandedIn :: Target -> [Post] -> Post -> [WorkId]
strandedIn target posts post =
  case (target, filter isUnsent posts) of
    (NewThread _ (OnLines _), [only])
      | only == post -> Maybe.mapMaybe postWork (filter isLocalPost posts)
    _ -> []

newestPost :: [Post] -> Maybe Post
newestPost posts =
  let
    (own, remote) = List.partition (Maybe.isJust . postWork) posts
    newestOwn = fmap (List.maximumBy (Ord.comparing (\p -> storedId =<< postWork p))) (NEL.nonEmpty own)
    newestRemote = fmap (List.maximumBy (Ord.comparing postStamp)) (NEL.nonEmpty remote)
  in
    case (newestOwn, newestRemote) of
      (Just o, Just r) | Just ownAt <- postStamp o, Just remoteAt <- postStamp r, remoteAt > ownAt -> Just r
      (Just o, _) -> Just o
      (Nothing, r) -> r

postStamp :: Post -> Maybe T.Text
postStamp p =
  case postState p of
    Posted _ at _ -> Just at
    Local at -> Just at
    Proposal _ at -> Just at
    Draft -> Nothing

data Venue
  = ReviewThread (Maybe Store.RemoteThreadId) Store.Resolution
  | PullComments
  | ReviewSummary Store.ReviewId T.Text
  | LocalOnly Store.Verdict
  deriving (Eq, Show)

data ConversationId
  = ThreadConversation Store.RemoteThreadId
  | NoteConversation LocalId
  | PullConversation
  | ReviewConversation Store.ReviewId
  deriving (Eq, Ord, Show)

conversationIdText :: ConversationId -> T.Text
conversationIdText cid =
  case cid of
    ThreadConversation (Store.RemoteThreadId t) -> t
    NoteConversation (LocalId l) -> l
    PullConversation -> "pull"
    ReviewConversation (Store.ReviewId r) -> "review:" <> T.pack (show r)

parseConversationId :: [Conversation] -> T.Text -> Maybe ConversationId
parseConversationId convs t =
  List.find ((== t) . conversationIdText) (map convId convs)

data Conversation = Conversation
  { convId :: ConversationId
  , convAnchor :: Anchor
  , convVenue :: Venue
  , convTarget :: Target
  , convPosts :: [Post]
  }
  deriving (Eq, Show)

conversations :: Remote -> OwnWork -> [Conversation]
conversations remote own =
  let
    viewer = remoteViewer remote
    threads = map (threadConversation viewer own) (remoteThreads remote)
    known = Map.fromList (map (\t -> (remoteThreadId t, ())) (remoteThreads remote))
    rootIds = Map.fromList (map (\t -> (remoteCommentId (NEL.head (remoteThreadComments t)), ())) (remoteThreads remote))
    unsubmitted (target, items) =
      case target of
        NewThread _ OnPull -> Nothing
        NewThread lid anchor
          | maybe (any isUnsent (workPosts items)) (`Map.notMember` rootIds) (Map.lookup lid (workSubmitted own)) ->
              Just (newThreadConversation lid anchor items)
        OnLinesOnly lid lineSpan verdict -> Just (noteConversation lid lineSpan verdict items)
        OnThread tid
          | Map.notMember tid known -> Just (orphanThreadConversation tid items)
        _ -> Nothing
    locals = Maybe.mapMaybe unsubmitted (Map.toList (workItems own))
    pull =
      if null (remoteComments remote) && not (hasPullWork own)
        then []
        else [pullConversation own remote]
    reviews = map (reviewConversation viewer) (remoteReviews remote)
  in
    threads ++ locals ++ pull ++ reviews

conversationFor :: ConversationId -> [Conversation] -> Maybe Conversation
conversationFor cid = List.find ((== cid) . convId)

conversationTime :: Conversation -> T.Text
conversationTime conv =
  let
    at p = case postState p of
      Posted _ t _ -> Just t
      Local t -> Just t
      _ -> Nothing
  in
    Maybe.fromMaybe "" (Maybe.listToMaybe (Maybe.mapMaybe at (convPosts conv)))

{- | A note grown to cover more lines: the union of both spans, in line
order, keeping the first span's commit.
-}
spanUnion :: LineSpan -> LineSpan -> LineSpan
spanUnion a b =
  let
    merged = List.sortOn (\l -> (slLineNo l, not (T.isPrefixOf "-" (slText l)))) (List.nubBy (\x y -> slKey x == slKey y) (NEL.toList (spanLines a) ++ NEL.toList (spanLines b)))
  in
    case merged of
      (l : ls) -> a {spanLines = l NEL.:| ls}
      [] -> a

extractContext :: Int -> [T.Text] -> NEL.NonEmpty SpanLine -> [ContextLine]
extractContext radius fileLines marked =
  case NEL.nonEmpty (filter (> 0) (map slLineNo (NEL.toList marked))) of
    Nothing -> []
    Just numbers ->
      let
        lo = max 1 (minimum numbers - radius)
        hi = min (length fileLines) (maximum numbers + radius)
        window = List.take (hi - lo + 1) (drop (lo - 1) (zip [1 ..] fileLines))
        clipped = map (\(n, t) -> ContextLine n (T.take maxContextLine t)) window
        totals = drop 1 (scanl (+) 0 (map (T.length . clText) clipped))
      in
        map snd (takeWhile ((<= maxContextChars) . fst) (zip totals clipped))

contextRadius :: Int
contextRadius = 8

maxContextLine :: Int
maxContextLine = 2000

maxContextChars :: Int
maxContextChars = 16000

data JoinedSpan = JoinedSpan
  { jsSpan :: LineSpan
  , jsContext :: [ContextLine]
  }
  deriving (Eq, Show)

joinedContext :: Int -> [T.Text] -> Map.Map Store.LineKey Int -> LineSpan -> LineSpan -> JoinedSpan
joinedContext radius fileLines current old new =
  let
    moved = relocated current old
    grown = spanUnion moved new
    framed = if spanSide new == spanSide old then spanLines grown else spanLines moved
  in
    JoinedSpan {jsSpan = grown, jsContext = extractContext radius fileLines framed}

relocated :: Map.Map Store.LineKey Int -> LineSpan -> LineSpan
relocated current lineSpan =
  let
    move l = l {slLineNo = Map.findWithDefault (slLineNo l) (slKey l) current}
  in
    lineSpan {spanLines = fmap move (spanLines lineSpan)}

hasPullWork :: OwnWork -> Bool
hasPullWork own =
  any
    ( \target -> case target of
        NewThread _ OnPull -> True
        OnComment _ -> True
        _ -> False
    )
    (Map.keys (workItems own))

threadConversation :: Maybe Login -> OwnWork -> RemoteThread -> Conversation
threadConversation viewer own t =
  let
    tid = remoteThreadId t
    direct = Map.findWithDefault [] (OnThread tid) (workItems own)
    editOf (_, w) = case w of
      Edit cid b -> Just (cid, b)
      _ -> Nothing
    edits = Map.fromList (Maybe.mapMaybe editOf direct)
    posted = map (remotePost viewer edits) (NEL.toList (remoteThreadComments t))
    rootId = remoteCommentId (NEL.head (remoteThreadComments t))
    carriedFrom (target, items) = case target of
      NewThread lid _ | Map.lookup lid (workSubmitted own) == Just rootId -> items
      _ -> []
    carried = foldMap carriedFrom (Map.toList (workItems own))
  in
    Conversation
      { convId = ThreadConversation tid
      , convAnchor = threadAnchor t
      , convVenue = ReviewThread (Just tid) (remoteThreadResolution t)
      , convTarget = OnThread tid
      , convPosts = posted ++ workPosts (List.sortOn fst (direct ++ carried))
      }

orphanThreadConversation :: Store.RemoteThreadId -> [(WorkId, Work)] -> Conversation
orphanThreadConversation tid items =
  Conversation
    { convId = ThreadConversation tid
    , convAnchor = OnPull
    , convVenue = ReviewThread (Just tid) Store.Unresolved
    , convTarget = OnThread tid
    , convPosts = workPosts items
    }

remotePost :: Maybe Login -> Map.Map Store.CommentId Markdown -> RemoteComment -> Post
remotePost viewer edits c =
  let
    cid = remoteCommentId c
    author = remoteAuthor viewer (remoteCommentAuthor c)
    edited =
      if remoteCommentUpdatedAt c /= remoteCommentCreatedAt c
        then Just (remoteCommentUpdatedAt c)
        else Nothing
  in
    Post
      { postAuthor = author
      , postBody = Map.findWithDefault (remoteCommentBody c) cid edits
      , postState = Posted cid (remoteCommentCreatedAt c) edited
      , postReactions = remoteCommentReactions c
      , postWork = Nothing
      , postUrl = Just (remoteCommentUrl c)
      , postAnswers = Nothing
      }

workPosts :: [(WorkId, Work)] -> [Post]
workPosts items =
  let
    post (wid, w) =
      case w of
        Proposed name b at -> Just (Post (Agent name) b (Proposal name at) [] (Just wid) Nothing Nothing)
        Pending author b -> Just (Post author b Draft [] (Just wid) Nothing Nothing)
        Aside author b at -> Just (Post author b (Local at) [] (Just wid) Nothing Nothing)
        Edit _ _ -> Nothing
  in
    inSections (Maybe.mapMaybe post items)

inSections :: [Post] -> [Post]
inSections = List.sortOn (postSection . postState)

data PostSection = BoundForGitHub | LocalTalk | AgentProposal
  deriving (Eq, Ord)

postSection :: PostState -> PostSection
postSection s =
  case s of
    Posted {} -> BoundForGitHub
    Draft -> BoundForGitHub
    Local _ -> LocalTalk
    Proposal _ _ -> AgentProposal

newThreadConversation :: LocalId -> Anchor -> [(WorkId, Work)] -> Conversation
newThreadConversation lid anchor items =
  Conversation
    { convId = NoteConversation lid
    , convAnchor = anchor
    , convVenue = ReviewThread Nothing Store.Unresolved
    , convTarget = NewThread lid anchor
    , convPosts = workPosts items
    }

noteConversation :: LocalId -> LineSpan -> Store.Verdict -> [(WorkId, Work)] -> Conversation
noteConversation lid lineSpan verdict items =
  Conversation
    { convId = NoteConversation lid
    , convAnchor = OnLines lineSpan
    , convVenue = LocalOnly verdict
    , convTarget = OnLinesOnly lid lineSpan verdict
    , convPosts = workPosts items
    }

pullConversation :: OwnWork -> Remote -> Conversation
pullConversation own remote =
  let
    viewer = remoteViewer remote
    posted c =
      let
        author = remoteAuthor viewer (pullCommentAuthor c)
        edited =
          if pullCommentUpdatedAt c /= pullCommentCreatedAt c
            then Just (pullCommentUpdatedAt c)
            else Nothing
      in
        Post
          { postAuthor = author
          , postBody = pullCommentBody c
          , postState = Posted (pullCommentId c) (pullCommentCreatedAt c) edited
          , postReactions = pullCommentReactions c
          , postWork = Nothing
          , postUrl = Just (pullCommentUrl c)
          , postAnswers = Nothing
          }
    answering (target, items) =
      case target of
        OnComment cid -> map (\p -> p {postAnswers = Just cid}) (workPosts items)
        NewThread _ OnPull -> workPosts items
        _ -> []
    pullLocal target = case target of
      NewThread l OnPull -> Just l
      _ -> Nothing
    lid = Maybe.fromMaybe (LocalId "pull") (Maybe.listToMaybe (Maybe.mapMaybe pullLocal (Map.keys (workItems own))))
  in
    Conversation
      { convId = PullConversation
      , convAnchor = OnPull
      , convVenue = PullComments
      , convTarget = NewThread lid OnPull
      , convPosts = inSections (map posted (remoteComments remote) ++ concatMap answering (Map.toList (workItems own)))
      }

reviewConversation :: Maybe Login -> RemoteReview -> Conversation
reviewConversation viewer r =
  Conversation
    { convId = ReviewConversation (remoteReviewId r)
    , convAnchor = OnPull
    , convVenue = ReviewSummary (remoteReviewId r) (remoteReviewState r)
    , convTarget = NewThread (LocalId "pull") OnPull
    , convPosts =
        [ Post
            { postAuthor = remoteAuthor viewer (remoteReviewAuthor r)
            , postBody = remoteReviewBody r
            , postState = Posted (Store.CommentId (Store.reviewIdToInt64 (remoteReviewId r))) (remoteReviewSubmittedAt r) Nothing
            , postReactions = []
            , postWork = Nothing
            , postUrl = Just (remoteReviewUrl r)
            , postAnswers = Nothing
            }
        ]
    }

storedId :: WorkId -> Maybe Int
storedId i =
  case i of
    StoredWork n -> Just n
    LegacyPost _ _ -> Nothing

addWork :: Target -> Work -> OwnWork -> OwnWork
addWork target w own =
  let
    wid = StoredWork (1 + maximum (0 : Maybe.mapMaybe (storedId . fst) (concat (Map.elems (workItems own)))))
  in
    own {workItems = Map.insertWith (flip (++)) target [(wid, w)] (workItems own)}

comment :: Anchor -> LocalId -> Markdown -> OwnWork -> OwnWork
comment anchor lid = addWork (NewThread lid anchor) . Pending Viewer

reply :: Target -> Markdown -> OwnWork -> OwnWork
reply target = addWork target . Pending Viewer

ask :: Target -> Author -> T.Text -> Markdown -> OwnWork -> OwnWork
ask target author at body = addWork target (Aside author body at)

edit :: WorkId -> Markdown -> OwnWork -> OwnWork
edit wid body own =
  let
    rewriteItem (i, w) =
      if i == wid
        then
          ( i
          , case w of
              Pending author _ -> Pending author body
              Proposed name _ at -> Proposed name body at
              Aside author _ at -> Aside author body at
              Edit cid _ -> Edit cid body
          )
        else (i, w)
  in
    own {workItems = Map.map (map rewriteItem) (workItems own)}

rewrite :: Target -> Store.CommentId -> Markdown -> OwnWork -> OwnWork
rewrite target cid body = addWork target (Edit cid body)

discard :: WorkId -> OwnWork -> OwnWork
discard wid own =
  own {workItems = Map.filter (not . null) (Map.map (filter ((/= wid) . fst)) (workItems own))}

take :: WorkId -> OwnWork -> OwnWork
take wid own =
  let
    taken (i, w) =
      case w of
        Proposed _ b _ | i == wid -> (i, Pending Viewer b)
        _ -> (i, w)
  in
    own {workItems = Map.map (map taken) (workItems own)}

newest :: Target -> OwnWork -> Maybe WorkId
newest target own =
  case reverse (Map.findWithDefault [] target (workItems own)) of
    ((wid, _) : _) -> Just wid
    [] -> Nothing

workOf :: [Conversation] -> [(WorkId, Post)]
workOf convs =
  let
    ownPost p = fmap (\wid -> (wid, p)) (postWork p)
  in
    Maybe.mapMaybe ownPost (concatMap convPosts convs)

pendingOf :: OwnWork -> [(Target, WorkId, Work)]
pendingOf own =
  let
    pendingIn (target, items) =
      Maybe.mapMaybe
        ( \(wid, w) -> case w of
            Pending _ _ -> Just (target, wid, w)
            _ -> Nothing
        )
        items
  in
    foldMap pendingIn (Map.toList (workItems own))

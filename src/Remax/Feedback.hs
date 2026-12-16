{-# LANGUAGE OverloadedStrings #-}

module Remax.Feedback
  ( Listed (..)
  , ListedLine (..)
  , LinesInFile (..)
  , linesInFileText
  , Party (..)
  , partyText
  , parseParty
  , listedParty
  , awaits
  , isBot
  , listFor
  , digestOf
  , IdResolution (..)
  , resolveId
  , shortIds
  , Reply (..)
  , replyTo
  , Drafted (..)
  , commentOnHunk
  , Noted (..)
  , NoteContext (..)
  , noteOnLines
  , proposeOn
  , Withdrawal (..)
  , withdrawOn
  , listedJson
  , agentName
  , authorWord
  ) where

import Control.Monad qualified as Monad
import Data.Char qualified as Char
import Data.List qualified as List
import Data.List.NonEmpty qualified as NEL
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Set qualified as Set
import Data.Text qualified as T
import Database.SQLite.Simple qualified as SQLite
import Remax.Conversation qualified as Conv
import Remax.Git qualified as Git
import Remax.Hunks qualified as Hunks
import Remax.Json qualified as Json
import Remax.Key qualified as Key
import Remax.LineRange qualified as LineRange
import Remax.RemoteCache qualified as RemoteCache
import Remax.Store qualified as Store
import Remax.WorkStore qualified as WorkStore
import System.FilePath ((</>))

agentName :: Conv.AgentName
agentName = Conv.AgentName "claude"

data ListedLine = ListedLine
  { listedLineNo :: Maybe Int
  , listedLineText :: T.Text
  , listedLineVerdict :: Maybe Store.Verdict
  }
  deriving (Eq, Show)

{- | One conversation as the agent sees it: a GitHub thread, a note, or
a line with a verdict and nothing said about it yet.
-}
data Listed = Listed
  { listedId :: T.Text
  , listedRepo :: FilePath
  , listedKind :: T.Text
  , listedFile :: Maybe T.Text
  , listedLines :: [ListedLine]
  , listedPosts :: [Conv.Post]
  , listedCommit :: Maybe T.Text
  , listedLinesInFile :: Maybe LinesInFile
  , listedUpdatedAt :: T.Text
  , listedTarget :: Maybe Conv.Target
  , listedVerdictKeys :: [Store.LineKey]
  , listedScope :: WorkStore.ConversationScope
  }
  deriving (Eq, Show)

{- | Whose turn it is: the agent's when the newest post is the
reviewer's or a GitHub reviewer's, the reviewer's after the agent
spoke, and nobody's on a verdict with no note yet.
-}
data Party = AwaitingNote | AwaitingAgent | AwaitingReviewer
  deriving (Eq, Show)

partyText :: Party -> T.Text
partyText p =
  case p of
    AwaitingNote -> "note"
    AwaitingAgent -> "agent"
    AwaitingReviewer -> "reviewer"

parseParty :: T.Text -> Maybe Party
parseParty t =
  case t of
    "note" -> Just AwaitingNote
    "agent" -> Just AwaitingAgent
    "reviewer" -> Just AwaitingReviewer
    _ -> Nothing

listedParty :: Listed -> Party
listedParty l =
  case Conv.newestPost (listedPosts l) of
    Nothing -> AwaitingNote
    Just newest -> case Conv.postAuthor newest of
      Conv.Agent _ -> AwaitingReviewer
      _ -> AwaitingAgent

{- | Everything to list for a repository: the conversations the session
draws, from the store and the last poll's cache, then the lines with a
verdict that no conversation covers.
-}
listFor :: SQLite.Connection -> FilePath -> IO [Listed]
listFor conn root = fmap snd (listScoped (\p -> T.lines <$> Git.readFileOr "" (root </> T.unpack p)) conn root)

listScoped :: (T.Text -> IO [T.Text]) -> SQLite.Connection -> FilePath -> IO (Maybe Int, [Listed])
listScoped readWorking conn root = do
  let
    repo = T.pack root
  cached <- RemoteCache.readRemote repo
  let
    (pull, remote) = case cached of
      Just c -> (Just (RemoteCache.cachedPull c), RemoteCache.cachedRemote c)
      Nothing -> (Nothing, Conv.emptyRemote)
  let
    checkout = WorkStore.Scope {WorkStore.scopeRepo = repo, WorkStore.scopePull = pull}
  own <- WorkStore.loadWork conn checkout
  rows <- Store.punchRows conn repo
  let
    convs = filter speaks (Conv.conversations remote own)
    speaks conv = case Conv.convVenue conv of
      Conv.ReviewSummary _ state -> state /= "COMMENTED" || any (not . T.null . T.strip . Conv.markdownText . Conv.postBody) (Conv.convPosts conv)
      _ -> True
  texts <- positionTexts root pull convs
  scopes <- mapM (WorkStore.conversationScope conn checkout . Conv.convTarget) convs
  let
    paths = Set.fromList (Maybe.mapMaybe (fmap fst . placedLines) convs ++ map Store.punchFile rows)
  working <- Map.fromList <$> mapM (\p -> fmap ((,) p) (readWorking p)) (Set.toList paths)
  let
    standing (path, placed) = linesInFile (Map.findWithDefault [] path working) placed
    listedConvs = zipWith (fromConversation root rows texts standing) scopes convs
    covered = Map.fromList (map (\k -> (k, ())) (concatMap listedVerdictKeys listedConvs))
    bare = filter (\r -> Map.notMember (Store.punchKey r) covered) rows
    bareGroups = Map.fromListWith (flip (++)) (map (\r -> ((Store.punchFile r, Store.punchCommitSha r), [r])) bare)
  pure (pull, listedConvs ++ map (bareListed root standing) (Map.elems bareGroups))

positionTexts :: FilePath -> Maybe Int -> [Conv.Conversation] -> IO (Map.Map (Conv.Side, T.Text) [T.Text])
positionTexts root pull convs =
  case pull of
    Nothing -> pure Map.empty
    Just n -> do
      let
        wanted = List.nub (Maybe.mapMaybe (\c -> case Conv.convAnchor c of Conv.OnPosition pos -> Just (Conv.posSide pos, Conv.posPath pos); _ -> Nothing) convs)
        refOf side = if side == Conv.HeadSide then Git.pullHeadRef n else Git.pullBaseRef n
      found <- Monad.forM wanted $ \(side, path) -> do
        got <- Git.refContent root (refOf side) (T.unpack path)
        pure $ case got of
          Just (Git.RefText ls) -> Just ((side, path), ls)
          _ -> Nothing
      pure (Map.fromList (Maybe.catMaybes found))

placedLines :: Conv.Conversation -> Maybe (T.Text, [(Int, T.Text)])
placedLines conv =
  case Conv.convAnchor conv of
    Conv.OnLines lineSpan -> Just (Conv.spanPath lineSpan, Maybe.mapMaybe (\l -> traverse unmarked (Conv.slLineNo l, Conv.slText l)) (NEL.toList (Conv.spanLines lineSpan)))
    _ -> Nothing

unmarked :: T.Text -> Maybe T.Text
unmarked line =
  case T.uncons line of
    Just ('+', rest) -> Just rest
    Just (' ', rest) -> Just rest
    _ -> Nothing

fromConversation :: FilePath -> [Store.PunchRow] -> Map.Map (Conv.Side, T.Text) [T.Text] -> ((T.Text, [(Int, T.Text)]) -> Maybe LinesInFile) -> WorkStore.ConversationScope -> Conv.Conversation -> Listed
fromConversation root rows texts standing scope conv =
  let
    textAt pos n = Maybe.fromMaybe "" (Maybe.listToMaybe (drop (n - 1) (Map.findWithDefault [] (Conv.posSide pos, Conv.posPath pos) texts)))
    verdictOf k = Maybe.listToMaybe (map Store.punchVerdict (filter ((== k) . Store.punchKey) rows))
    (file, lines_, keys, commit) = case Conv.convAnchor conv of
      Conv.OnLines lineSpan ->
        ( Just (Conv.spanPath lineSpan)
        , map (\l -> ListedLine (Just (Conv.slLineNo l)) (Conv.slText l) (verdictOf (Conv.slKey l))) (NEL.toList (Conv.spanLines lineSpan))
        , Conv.spanKeys lineSpan
        , fmap Conv.commitShaToText (Conv.spanAt lineSpan)
        )
      Conv.OnPosition pos ->
        ( Just (Conv.posPath pos)
        , map (\n -> ListedLine (Just n) (textAt pos n) Nothing) [Maybe.fromMaybe (Conv.posLine pos) (Conv.posStartLine pos) .. Conv.posLine pos]
        , []
        , Nothing
        )
      Conv.OnOutdated out -> (Just (Conv.outPath out), [ListedLine (Just (Conv.outLine out)) "" Nothing], [], Just (Conv.commitShaToText (Conv.outCommit out)))
      Conv.OnPull -> (Nothing, [], [], Nothing)
    kind = case Conv.convVenue conv of
      Conv.ReviewThread (Just _) _ -> "thread"
      Conv.ReviewThread Nothing _ -> "draft"
      Conv.PullComments -> "pull"
      Conv.ReviewSummary _ _ -> "review"
      Conv.LocalOnly _ -> "note"
    updated = Maybe.fromMaybe "" (Maybe.listToMaybe (reverse (Maybe.mapMaybe postTime (Conv.convPosts conv))))
  in
    Listed
      { listedId = Conv.conversationIdText (Conv.convId conv)
      , listedRepo = root
      , listedKind = kind
      , listedFile = file
      , listedLines = lines_
      , listedPosts = Conv.convPosts conv
      , listedCommit = commit
      , listedLinesInFile = standing =<< placedLines conv
      , listedUpdatedAt = updated
      , listedTarget = Just (Conv.convTarget conv)
      , listedVerdictKeys = keys
      , listedScope = scope
      }

postTime :: Conv.Post -> Maybe T.Text
postTime p =
  case Conv.postState p of
    Conv.Posted _ at _ -> Just at
    Conv.Local at -> Just at
    _ -> Nothing

{- | Lines with a verdict and no note draw no conversation yet; they
list under the name a note on them would take.
-}
bareListed :: FilePath -> ((T.Text, [(Int, T.Text)]) -> Maybe LinesInFile) -> [Store.PunchRow] -> Listed
bareListed root standing rows =
  let
    byFirstFlag = List.sort (map (\r -> (Store.punchFlaggedAt r, Store.lineKeyToText (Store.punchKey r))) rows)
    placed = Maybe.mapMaybe (\r -> (\n -> traverse unmarked (n, Store.punchLine r)) =<< Store.punchLineNo r) rows
  in
    Listed
      { listedId = Key.noteGroupId (T.pack root) (take 1 (map snd byFirstFlag))
      , listedRepo = root
      , listedKind = "note"
      , listedFile = fmap Store.punchFile (Maybe.listToMaybe rows)
      , listedLines = map (\r -> ListedLine (Store.punchLineNo r) (Store.punchLine r) (Just (Store.punchVerdict r))) rows
      , listedPosts = []
      , listedCommit = Store.punchCommitSha =<< Maybe.listToMaybe rows
      , listedLinesInFile = (\r -> standing (Store.punchFile r, placed)) =<< Maybe.listToMaybe rows
      , listedUpdatedAt = maximum ("" : map Store.punchAt rows)
      , listedTarget = Nothing
      , listedVerdictKeys = map Store.punchKey rows
      , listedScope = WorkStore.RepoWide
      }

awaits :: Maybe Party -> Listed -> Bool
awaits party l =
  case party of
    Nothing -> True
    Just AwaitingAgent ->
      listedParty l == AwaitingAgent
        && listedKind l `notElem` ["pull", "review"]
        && not (maybe False (isBot . Conv.postAuthor) (Conv.newestPost (listedPosts l)))
    Just p -> listedParty l == p

isBot :: Conv.Author -> Bool
isBot a =
  case a of
    Conv.Person (Conv.Login login) ->
      let
        lower = T.toLower login
      in
        "[bot]" `T.isSuffixOf` lower || lower `elem` ["copilot", "copilot-pull-request-reviewer"]
    _ -> False

data LinesInFile = AllInFile | SomeInFile | NoneInFile
  deriving (Eq, Show)

linesInFileText :: LinesInFile -> T.Text
linesInFileText l =
  case l of
    AllInFile -> "all"
    SomeInFile -> "some"
    NoneInFile -> "none"

linesInFile :: [T.Text] -> [(Int, T.Text)] -> Maybe LinesInFile
linesInFile fileLines placed =
  let
    lineAt = Map.fromList (zip [1 ..] fileLines)
    positionsOf = Map.fromListWith (flip (<>)) (zip fileLines (map pure [1 ..]))
    anchors = filter (T.any Char.isAlphaNum . snd) placed
    shifts = List.nub (concatMap (\(n, text) -> map (subtract n) (Map.findWithDefault [] text positionsOf)) anchors)
    matchesAt shift = length (filter (\(n, text) -> Map.lookup (n + shift) lineAt == Just text) placed)
    best = maximum (0 : map matchesAt shifts)
  in
    if null anchors
      then Nothing
      else Just (placement best)
 where
  placement best
    | best == length placed = AllInFile
    | best > 0 = SomeInFile
    | otherwise = NoneInFile

{- | What a wait watches: each conversation's newest
post, so a new one from the reviewer or from GitHub wakes it.
-}
digestOf :: Maybe Party -> [Listed] -> [(T.Text, T.Text)]
digestOf party listed =
  let
    line l =
      maybe "" (\p -> Conv.authorText (Conv.postAuthor p) <> "\t" <> Conv.markdownText (Conv.postBody p)) (Conv.newestPost (listedPosts l))
  in
    map (\l -> (listedId l, line l)) (filter (awaits party) listed)

data IdResolution = ResolvedId T.Text | AmbiguousId [T.Text] | UnknownId
  deriving (Eq, Show)

resolveId :: [T.Text] -> T.Text -> IdResolution
resolveId ids given
  | given `elem` ids = ResolvedId given
  | otherwise =
      case List.nub (filter (given `T.isPrefixOf`) ids) of
        [] -> UnknownId
        [only] -> ResolvedId only
        several -> AmbiguousId several

shortIds :: [T.Text] -> Map.Map T.Text T.Text
shortIds ids =
  let
    sorted = Set.toAscList (Set.fromList ids)
    shared a b = maybe 0 (\(p, _, _) -> T.length p) (T.commonPrefixes a b)
    neighbours = zip3 (Nothing : map Just sorted) sorted (map Just (drop 1 sorted) ++ [Nothing])
    shortest (before, i, after) =
      let
        n = max 8 (1 + maximum (0 : map (shared i) (Maybe.catMaybes [before, after])))
      in
        (i, if n >= T.length i then i else T.take n i)
  in
    Map.fromList (map shortest neighbours)

data Reply = Replied Int WorkStore.ConversationScope | NoSuchConversation

{- | The agent's local post on a conversation named by its id. A verdict
with no note yet takes a fresh note on its lines.
-}
replyTo :: SQLite.Connection -> FilePath -> T.Text -> T.Text -> IO Reply
replyTo conn root target text = do
  (pull, listed) <- listScoped (const (pure [])) conn root
  let
    repo = T.pack root
    scope = WorkStore.Scope {WorkStore.scopeRepo = repo, WorkStore.scopePull = pull}
    body = Conv.Markdown text
  case List.find ((== target) . listedId) listed of
    Nothing -> pure NoSuchConversation
    Just l ->
      case listedTarget l of
        Just t -> do
          _ <- WorkStore.addAside conn scope t (Conv.Agent agentName) body
          fmap (Replied (max 1 (length (listedLines l)))) (WorkStore.conversationScope conn scope t)
        Nothing ->
          case (listedFile l, NEL.nonEmpty (Maybe.mapMaybe spanLine (zip (listedVerdictKeys l) (listedLines l)))) of
            (Just file, Just spanLines) -> do
              let
                verdict = Maybe.fromMaybe Store.Questioned (Maybe.listToMaybe (Maybe.mapMaybe listedLineVerdict (listedLines l)))
                lineSpan = Conv.LineSpan {Conv.spanPath = file, Conv.spanSide = Conv.HeadSide, Conv.spanLines = spanLines, Conv.spanAt = fmap Conv.CommitSha (listedCommit l), Conv.spanBlob = Nothing}
                note = Conv.OnLinesOnly (Conv.LocalId target) lineSpan verdict
              _ <- WorkStore.addAside conn scope note (Conv.Agent agentName) body
              fmap (Replied (length (listedLines l))) (WorkStore.conversationScope conn scope note)
            _ -> pure NoSuchConversation

spanLine :: (Store.LineKey, ListedLine) -> Maybe Conv.SpanLine
spanLine (key, line) = do
  n <- listedLineNo line
  Just (Conv.SpanLine key n (listedLineText line))

{- | A comment the agent proposes on a hunk, which the reviewer takes as
their own before it can be submitted.
-}
data Drafted = Drafted Conv.LocalId WorkStore.ConversationScope | EmptyHunk

commentOnHunk :: SQLite.Connection -> FilePath -> Maybe Int -> Hunks.Hunk -> T.Text -> IO Drafted
commentOnHunk conn root pull hunk text = do
  let
    repo = T.pack root
    scope = WorkStore.Scope {WorkStore.scopeRepo = repo, WorkStore.scopePull = pull}
    numbers = zip [0 :: Int ..] (Hunks.hunkNumbers hunk)
    heads = Maybe.mapMaybe (\(i, n) -> case n of Hunks.OnHead h -> Just (i, h); _ -> Nothing) numbers
    side = if null heads then Conv.BaseSide else Conv.HeadSide
    lineNo (i, n) = case n of
      Hunks.OnHead h -> h
      Hunks.OnBase b
        | side == Conv.BaseSide -> b
        | otherwise -> Maybe.fromMaybe b (Maybe.listToMaybe (map snd (filter ((> i) . fst) heads) ++ reverse (map snd (filter ((< i) . fst) heads))))
    spanLines = zipWith (\n (k, l) -> Conv.SpanLine (Store.LineKey k) (lineNo n) l) numbers (zip (Hunks.hunkKeys hunk) (Hunks.hunkLines hunk))
  lid <- WorkStore.newLocalId repo (map Store.LineKey (Hunks.hunkKeys hunk))
  case NEL.nonEmpty spanLines of
    Nothing -> pure EmptyHunk
    Just ne -> do
      let
        lineSpan = Conv.LineSpan {Conv.spanPath = T.pack (Hunks.hunkFile hunk), Conv.spanSide = side, Conv.spanLines = ne, Conv.spanAt = Nothing, Conv.spanBlob = Nothing}
        draft = Conv.NewThread lid (Conv.OnLines lineSpan)
      _ <- WorkStore.setProposal conn scope draft agentName (Conv.Markdown text)
      fmap (Drafted lid) (WorkStore.conversationScope conn scope draft)

data Noted = Noted Conv.ConversationId [Conv.SpanLine] | NoChangedLines

data NoteContext = NoteContext
  { ncHead :: Maybe T.Text
  , ncBranch :: Maybe T.Text
  , ncFileLines :: [T.Text]
  , ncWriteBlob :: IO (Maybe T.Text)
  }

noteOnLines :: SQLite.Connection -> FilePath -> Maybe Int -> [Hunks.Hunk] -> NoteContext -> T.Text -> LineRange.Lines -> T.Text -> IO Noted
noteOnLines conn root pull hunks nc path ls text = do
  let
    repo = T.pack root
    scope = WorkStore.Scope {WorkStore.scopeRepo = repo, WorkStore.scopePull = pull}
    onHead (number, key, line) =
      case number of
        Hunks.OnHead n
          | LineRange.linesContain ls n -> Just (Conv.SpanLine (Store.LineKey key) n line)
        _ -> Nothing
    headLines h = Maybe.mapMaybe onHead (List.zip3 (Hunks.hunkNumbers h) (Hunks.hunkKeys h) (Hunks.hunkLines h))
    found = List.sortOn Conv.slLineNo (concatMap headLines (filter ((== path) . T.pack . Hunks.hunkFile) hunks))
  case NEL.nonEmpty found of
    Nothing -> pure NoChangedLines
    Just spanLines -> do
      lid <- WorkStore.newLocalId repo (map Conv.slKey found)
      blob <- ncWriteBlob nc
      let
        lineSpan =
          Conv.LineSpan
            { Conv.spanPath = path
            , Conv.spanSide = Conv.HeadSide
            , Conv.spanLines = spanLines
            , Conv.spanAt = fmap Conv.CommitSha (ncHead nc)
            , Conv.spanBlob = fmap Conv.BlobSha blob
            }
        meta = WorkStore.noteMetaFor (ncBranch nc) (ncFileLines nc) spanLines
      _ <- WorkStore.addNote conn scope lid lineSpan Store.Reviewed meta (Conv.Agent agentName) (Conv.Markdown text)
      pure (Noted (Conv.NoteConversation lid) found)

-- | The agent's proposed text on a conversation; the next replaces it.
proposeOn :: SQLite.Connection -> FilePath -> T.Text -> T.Text -> IO Reply
proposeOn conn root target text = do
  (pull, listed) <- listScoped (const (pure [])) conn root
  let
    scope = WorkStore.Scope {WorkStore.scopeRepo = T.pack root, WorkStore.scopePull = pull}
  case List.find ((== target) . listedId) listed of
    Just l
      | Just t <- listedTarget l -> do
          _ <- WorkStore.setProposal conn scope t agentName (Conv.Markdown text)
          fmap (Replied 1) (WorkStore.conversationScope conn scope t)
    _ -> pure NoSuchConversation

data Withdrawal = Withdrawn Int WorkStore.ConversationScope | NoProposal | NoConversation

withdrawOn :: SQLite.Connection -> FilePath -> T.Text -> IO Withdrawal
withdrawOn conn root target = do
  (_, listed) <- listScoped (const (pure [])) conn root
  case List.find ((== target) . listedId) listed of
    Nothing -> pure NoConversation
    Just l ->
      case (listedTarget l, Maybe.listToMaybe (Maybe.mapMaybe ownProposal (listedPosts l))) of
        (Just t, Just (post, wid)) -> do
          let
            stranded = Conv.strandedIn t (listedPosts l) post
          dropped <- WorkStore.withdrawProposal conn wid stranded
          pure (if dropped then Withdrawn (length stranded) (listedScope l) else NoProposal)
        _ -> pure NoProposal

ownProposal :: Conv.Post -> Maybe (Conv.Post, Conv.WorkId)
ownProposal p =
  case (Conv.postState p, Conv.postWork p) of
    (Conv.Proposal name _, Just wid) | name == agentName -> Just (p, wid)
    _ -> Nothing

listedJson :: Listed -> Json.Json
listedJson l =
  let
    str = Json.JString
    lineJson line =
      Json.JObject
        [ ("line_no", maybe Json.JNull (Json.JNumber . T.pack . show) (listedLineNo line))
        , ("line", str (listedLineText line))
        , ("verdict", maybe Json.JNull (str . Store.verdictText) (listedLineVerdict line))
        ]
    postJson p =
      Json.JObject
        [ ("author", str (authorWord (Conv.postAuthor p)))
        , ("body", str (Conv.markdownText (Conv.postBody p)))
        , ("state", str (stateWord (Conv.postState p)))
        ]
  in
    Json.JObject
      [ ("id", str (listedId l))
      , ("repo", str (T.pack (listedRepo l)))
      , ("kind", str (listedKind l))
      , ("file", maybe Json.JNull str (listedFile l))
      , ("commit_sha", maybe Json.JNull str (listedCommit l))
      , ("lines", Json.JArray (map lineJson (listedLines l)))
      , ("thread", Json.JArray (map postJson (listedPosts l)))
      , ("awaiting", str (partyText (listedParty l)))
      , ("lines_in_file", maybe Json.JNull (str . linesInFileText) (listedLinesInFile l))
      , ("updated_at", str (listedUpdatedAt l))
      , ("pull", maybe Json.JNull (Json.JNumber . T.pack . show) (WorkStore.scopeColumn (listedScope l)))
      ]

authorWord :: Conv.Author -> T.Text
authorWord a =
  case a of
    Conv.Viewer -> "reviewer"
    Conv.Person (Conv.Login login) -> login
    Conv.Agent (Conv.AgentName n) -> n

stateWord :: Conv.PostState -> T.Text
stateWord s =
  case s of
    Conv.Posted {} -> "posted"
    Conv.Draft -> "pending"
    Conv.Proposal _ _ -> "proposal"
    Conv.Local _ -> "local"

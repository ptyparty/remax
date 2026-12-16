{-# LANGUAGE OverloadedStrings #-}

module Remax.UI.Model.Work
  ( scopeOf
  , scopeFor
  , loadFor
  , reloadWork
  , withConversations
  , placeOutdated
  , remoteOf
  ) where

import Brick qualified as Brick
import Control.Applicative ((<|>))
import Control.Monad.IO.Class qualified as MonadIO
import Control.Monad.State qualified as State
import Data.List qualified as List
import Data.List.NonEmpty qualified as NEL
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Text qualified as T
import Database.SQLite.Simple qualified as SQLite
import Remax.Conversation qualified as Conv
import Remax.DiffModel qualified as DiffModel
import Remax.Git qualified as Git
import Remax.PullPoll qualified as PullPoll
import Remax.Store qualified as Store
import Remax.UI.Core.Anchor qualified as Anchor
import Remax.UI.Core.Types qualified as Types
import Remax.WorkStore qualified as WorkStore

scopeFor :: FilePath -> Git.ReviewMode -> WorkStore.Scope
scopeFor root mode =
  WorkStore.Scope
    { WorkStore.scopeRepo = T.pack root
    , WorkStore.scopePull = case Git.subjectOf mode of
        Git.Pull pr _ -> Just (Git.prNumber pr)
        _ -> Nothing
    }

scopeOf :: Types.St -> WorkStore.Scope
scopeOf st =
  let
    scope = scopeFor (Types.stRoot st) (Types.stMode st)
    held = fmap PullPoll.snapshotPull (Types.ppSnapshot (Types.stPullPoll st))
  in
    scope {WorkStore.scopePull = WorkStore.scopePull scope <|> held}

loadFor :: SQLite.Connection -> FilePath -> Git.ReviewMode -> IO Conv.OwnWork
loadFor conn root mode = WorkStore.loadWork conn (scopeFor root mode)

reloadWork :: Brick.EventM Types.Name Types.St ()
reloadWork = do
  st <- State.get
  own <- MonadIO.liftIO (WorkStore.loadWork (Types.stConn st) (scopeOf st))
  State.modify (\s -> withConversations s {Types.stWork = own})
  placeOutdated

{- | Find where each conversation whose lines left a file draws now: the
line the diff from its commit's copy of the file to the buffer maps
its first old line to.
-}
placeOutdated :: Brick.EventM Types.Name Types.St ()
placeOutdated = do
  st <- State.get
  placed <- MonadIO.liftIO (mapM (placeIn (Types.stRoot st) (Types.stConversations st)) (Types.stFiles st))
  State.modify (\s -> withConversations s {Types.stOutdated = Map.unions placed})

placeIn :: FilePath -> [Conv.Conversation] -> Types.FileView -> IO (Map.Map Conv.ConversationId Types.Outdated)
placeIn root convs fv = do
  let
    path = T.pack (Types.fvPath fv)
    byKey = Map.fromList (concatMap (\(i, r) -> map (\k -> (Store.LineKey k, i)) (Maybe.catMaybes [DiffModel.rKey r, DiffModel.rRemarkKey r])) (zip [0 :: Int ..] (Types.fvRows fv)))
    gone conv =
      case Conv.convAnchor conv of
        Conv.OnLines lineSpan
          | Conv.spanPath lineSpan == path
          , Just source <- spanSource lineSpan ->
              case Anchor.survives byKey lineSpan of
                Anchor.Gone -> Just (source, map (\l -> (Conv.slLineNo l, T.drop 1 (Conv.slText l))) (NEL.toList (Conv.spanLines lineSpan)))
                Anchor.Survives _ -> Nothing
        Conv.OnOutdated out
          | Conv.outPath out == path ->
              let
                lo = Maybe.fromMaybe (Conv.outLine out) (Conv.outStartLine out)
                hunk = filter (not . T.isPrefixOf "@@") (T.lines (Conv.outDiffHunk out))
                shown = reverse (take (Conv.outLine out - lo + 1) (reverse hunk))
              in
                Just (OldSource Nothing (Just (Conv.outCommit out)), zip [lo ..] (map (T.drop 1) shown))
        _ -> Nothing
    candidates = Maybe.mapMaybe (\c -> fmap (\g -> (Conv.convId c, g)) (gone c)) convs
    current = Types.bufferNewLines fv
  placed <- mapM (\(cid, (source, oldLines)) -> fmap (fmap (\n -> (cid, Types.Outdated path n))) (mapOldLines root path current source oldLines)) candidates
  pure (Map.fromList (Maybe.catMaybes placed))

{- | The note's blob of the buffer, or else the commit's copy of the
file, is the old side of the diff. Lines that copy does not hold,
written in a working tree, are put back at their numbers first, so the
diff can see them leave.
-}
mapOldLines :: FilePath -> T.Text -> [T.Text] -> OldSource -> [(Int, T.Text)] -> IO (Maybe Int)
mapOldLines root path current source oldLines = do
  old <- oldContent root path source
  pure $ case (old, oldLines) of
    (Just (Git.RefText ls), (firstNo, _) : _) ->
      let
        held = all (\(n, t) -> Maybe.listToMaybe (drop (n - 1) ls) == Just t) oldLines
        withLines = if held then ls else take (firstNo - 1) ls ++ map snd oldLines ++ drop (firstNo - 1) ls
      in
        Just (restingLine (DiffModel.diffRows DiffModel.WhitespaceMatters withLines current) firstNo)
    _ -> Nothing

data OldSource = OldSource
  { osBlob :: Maybe Conv.BlobSha
  , osCommit :: Maybe Conv.CommitSha
  }

spanSource :: Conv.LineSpan -> Maybe OldSource
spanSource lineSpan =
  let
    blob = case Conv.spanSide lineSpan of
      Conv.HeadSide -> Conv.spanBlob lineSpan
      Conv.BaseSide -> Nothing
  in
    case (blob, Conv.spanAt lineSpan) of
      (Nothing, Nothing) -> Nothing
      (b, sha) -> Just (OldSource b sha)

oldContent :: FilePath -> T.Text -> OldSource -> IO (Maybe Git.RefContent)
oldContent root path source = do
  fromBlob <- maybe (pure Nothing) (Git.blobContent root . Conv.blobShaToText) (osBlob source)
  case (fromBlob, osCommit source) of
    (Just content, _) -> pure (Just content)
    (Nothing, Just (Conv.CommitSha sha)) -> Git.refContent root sha (T.unpack path)
    (Nothing, Nothing) -> pure Nothing

{- | The current line an old line answers to: its own when it survived,
else the first line that follows where it was.
-}
restingLine :: [(Char, Maybe Int, T.Text)] -> Int -> Int
restingLine rows oldLine =
  let
    numbered = snd (List.mapAccumL (\base (mark, new, _) -> (if mark /= '+' then base + 1 else base, (mark, if mark /= '+' then Just base else Nothing, new))) 1 rows)
    after = dropWhile (\(_, base, _) -> maybe True (< oldLine) base) numbered
  in
    case Maybe.mapMaybe (\(_, _, new) -> new) after of
      (n : _) -> n + 1
      [] -> length (filter (\(m, _, _) -> m /= '-') rows)

remoteOf :: Types.St -> Conv.Remote
remoteOf st =
  case Types.ppSnapshot (Types.stPullPoll st) of
    Just snap -> PullPoll.snapshotRemote snap
    Nothing -> Conv.emptyRemote

withConversations :: Types.St -> Types.St
withConversations st =
  let
    convs = Conv.conversations (remoteOf st) (Types.stWork st)
  in
    st
      { Types.stConversations = convs
      , Types.stFiles = map (\fv -> fv {Types.fvThreads = Anchor.anchorIn (Types.stOutdated st) convs fv}) (Types.stFiles st)
      }

{-# LANGUAGE OverloadedStrings #-}

module Remax.UI.Core.Anchor
  ( anchorIn
  , coveredRows
  , rowKeys
  , conversationsAt
  , conversationsIn
  , survives
  , lineSpanFor
  , lineNumbersFor
  , numberedLinesFor
  , NumberedLine (..)
  , Survival (..)
  ) where

import Data.List qualified as List
import Data.List.NonEmpty qualified as NEL
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Set qualified as Set
import Data.Text qualified as T
import Remax.Conversation qualified as Conv
import Remax.DiffModel qualified as DiffModel
import Remax.Store qualified as Store
import Remax.UI.Core.Types qualified as Types

{- | Which display row each conversation of this file draws under: a
GitHub thread under the line GitHub numbers it at, a local anchor
under the last of its lines still in the file. Rows map to the
conversations that end on them, oldest first.
-}
anchorIn :: Map.Map Conv.ConversationId Types.Outdated -> [Conv.Conversation] -> Types.FileView -> Map.Map Int [Conv.ConversationId]
anchorIn outdated convs fv =
  let
    path = T.pack (Types.fvPath fv)
    rows = Types.fvRows fv
    located = zip [0 ..] (locate rows)
    byHead = Map.fromList (Maybe.mapMaybe (\(i, l) -> fmap (\n -> (n, i)) (locHead l)) located)
    byBase = Map.fromList (Maybe.mapMaybe (\(i, l) -> fmap (\n -> (n, i)) (locBase l)) located)
    byKey =
      Map.fromList
        ( concatMap
            (\(i, l) -> map (\k -> (Store.LineKey k, i)) (Maybe.catMaybes [DiffModel.rKey (locRow l), DiffModel.rRemarkKey (locRow l)]))
            located
        )
    rowFor conv =
      case Map.lookup (Conv.convId conv) outdated of
        Just place
          | Types.outdatedPath place == path ->
              fmap (\rowIx -> (rowIx, [Conv.convId conv])) (Map.lookup (Types.outdatedLine place) byHead)
          | otherwise -> Nothing
        Nothing -> do
          rowIx <- anchorRow path byHead byBase byKey (Conv.convAnchor conv)
          Just (rowIx, [Conv.convId conv])
    oldestFirst = List.sortOn Conv.conversationTime convs
  in
    Map.fromListWith (flip (++)) (Maybe.mapMaybe rowFor oldestFirst)

anchorRow ::
  T.Text ->
  Map.Map Int Int ->
  Map.Map Int Int ->
  Map.Map Store.LineKey Int ->
  Conv.Anchor ->
  Maybe Int
anchorRow path byHead byBase byKey anchor =
  case anchor of
    Conv.OnPosition pos
      | Conv.posPath pos == path ->
          case Conv.posSide pos of
            Conv.HeadSide -> Map.lookup (Conv.posLine pos) byHead
            Conv.BaseSide -> Map.lookup (Conv.posLine pos) byBase
    Conv.OnLines lineSpan
      | Conv.spanPath lineSpan == path ->
          case survives byKey lineSpan of
            Survives rowIx -> Just rowIx
            Gone -> Nothing
    _ -> Nothing

data Survival = Survives Int | Gone

{- | A note stays on its lines while its first and last lines survive
in order; it then draws under the last.
-}
survives :: Map.Map Store.LineKey Int -> Conv.LineSpan -> Survival
survives byKey lineSpan =
  let
    keys = Conv.spanKeys lineSpan
    first = Maybe.listToMaybe keys >>= (`Map.lookup` byKey)
    final = Maybe.listToMaybe (reverse keys) >>= (`Map.lookup` byKey)
  in
    case (first, final) of
      (Just a, Just b) | a <= b -> Survives b
      _ -> Gone

{- | The display rows inside an anchor's range: by their keys for a local
span, by their line number on the comment's side for a GitHub position.
-}
coveredRows :: T.Text -> [DiffModel.RowR] -> Conv.Anchor -> Set.Set Int
coveredRows path rows =
  let
    located = zip [0 ..] (locate rows)
    pick f = Set.fromList (Maybe.mapMaybe (\(i, l) -> if f l then Just i else Nothing) located)
    within pos n = n >= Maybe.fromMaybe (Conv.posLine pos) (Conv.posStartLine pos) && n <= Conv.posLine pos
  in
    \anchor -> case anchor of
      Conv.OnLines lineSpan
        | Conv.spanPath lineSpan == path ->
            pick (\l -> any (`elem` map Store.lineKeyToText (Conv.spanKeys lineSpan)) (rowKeys (locRow l)))
      Conv.OnPosition pos
        | Conv.posPath pos == path ->
            case Conv.posSide pos of
              Conv.HeadSide -> pick (maybe False (within pos) . locHead)
              Conv.BaseSide -> pick (maybe False (within pos) . locBase)
      _ -> Set.empty

rowKeys :: DiffModel.RowR -> [T.Text]
rowKeys r = Maybe.catMaybes [DiffModel.rKey r, DiffModel.rRemarkKey r]

conversationsAt :: Types.St -> Types.FileView -> Int -> [Conv.Conversation]
conversationsAt st fv rowIx =
  conversationsIn st (Map.findWithDefault [] rowIx (Types.fvThreads fv))

conversationsIn :: Types.St -> [Conv.ConversationId] -> [Conv.Conversation]
conversationsIn st ids =
  Maybe.mapMaybe (\cid -> Conv.conversationFor cid (Types.stConversations st)) ids

lineSpanFor :: Types.St -> Types.FileView -> [T.Text] -> Maybe Conv.LineSpan
lineSpanFor st fv keys =
  let
    wanted = Set.fromList keys
    indexed = zip [0 :: Int ..] (locate (Types.fvRows fv))
    keyOf l = Maybe.listToMaybe (filter (`Set.member` wanted) (rowKeys (locRow l)))
    picked = Maybe.mapMaybe (\(i, l) -> fmap (\k -> (i, l, k)) (keyOf l)) indexed
    allRemoved = all (\(_, l, _) -> DiffModel.rMark (locRow l) == '-') picked
    side = if allRemoved then Conv.BaseSide else Conv.HeadSide
    spanLine (i, l, k) = Conv.SpanLine (Store.LineKey k) (numberOn indexed side i l) (T.cons (DiffModel.rMark (locRow l)) (DiffModel.rText (locRow l)))
  in
    fmap
      ( \ne ->
          Conv.LineSpan
            { Conv.spanPath = T.pack (Types.fvPath fv)
            , Conv.spanSide = side
            , Conv.spanLines = ne
            , Conv.spanAt = fmap (Conv.CommitSha . fst) (Types.stHead st)
            , Conv.spanBlob = Nothing
            }
      )
      (NEL.nonEmpty (map spanLine picked))

lineNumbersFor :: [DiffModel.RowR] -> Conv.Side -> [Store.LineKey] -> Map.Map Store.LineKey Int
lineNumbersFor rows side keys =
  let
    wanted = Set.fromList (map Store.lineKeyToText keys)
    indexed = zip [0 :: Int ..] (locate rows)
    numbered (i, l) = map (\k -> (Store.LineKey k, numberOn indexed side i l)) (filter (`Set.member` wanted) (rowKeys (locRow l)))
  in
    Map.fromList (concatMap numbered indexed)

numberOn :: [(Int, Located)] -> Conv.Side -> Int -> Located -> Int
numberOn indexed side i l =
  let
    headNear = Maybe.listToMaybe (Maybe.mapMaybe (locHead . snd) (drop i indexed ++ reverse (take i indexed)))
  in
    case side of
      Conv.BaseSide -> Maybe.fromMaybe 0 (locBase l)
      Conv.HeadSide -> Maybe.fromMaybe 0 (Maybe.listToMaybe (Maybe.catMaybes [locHead l, headNear]))

data NumberedLine = NumberedLine
  { nlMark :: Char
  , nlBase :: Maybe Int
  , nlHead :: Maybe Int
  , nlText :: T.Text
  }

numberedLinesFor :: Types.FileView -> [T.Text] -> [NumberedLine]
numberedLinesFor fv keys =
  let
    wanted = Set.fromList keys
    picked = filter (any (`Set.member` wanted) . rowKeys . locRow) (locate (Types.fvRows fv))
    numbered l =
      NumberedLine
        { nlMark = DiffModel.rMark (locRow l)
        , nlBase = locBase l
        , nlHead = locHead l
        , nlText = DiffModel.rText (locRow l)
        }
  in
    map numbered picked

data Located = Located
  { locRow :: DiffModel.RowR
  , locBase :: Maybe Int
  , locHead :: Maybe Int
  }

{- | Each display row with its one-based line number on the base side
and on the head side, whichever of the two it has.
-}
locate :: [DiffModel.RowR] -> [Located]
locate =
  let
    go _ [] = []
    go base (r : rs) =
      let
        onBase = DiffModel.rMark r /= '+'
      in
        Located
          { locRow = r
          , locBase = if onBase then Just base else Nothing
          , locHead = fmap (+ 1) (DiffModel.rNewRow r)
          }
          : go (if onBase then base + 1 else base) rs
  in
    go 1

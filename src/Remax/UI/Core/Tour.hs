{-# LANGUAGE OverloadedStrings #-}

module Remax.UI.Core.Tour
  ( loadTourFor
  , installTour
  , recordView
  , tourOrder
  , tourAbsence
  , LeftOut (..)
  , tourLeftOut
  , leftOutText
  , tourStartedText
  , stepGroups
  , stepPosition
  ) where

import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Set qualified as Set
import Data.Text qualified as T
import Database.SQLite.Simple qualified as SQLite
import Remax.DiffModel qualified as DiffModel
import Remax.Git qualified as Git
import Remax.Remote qualified as Remote
import Remax.Store qualified as Store
import Remax.UI.Core.Types qualified as Types
import Remax.UI.Core.Verdict qualified as Verdict

loadTourFor :: SQLite.Connection -> FilePath -> Git.ReviewMode -> IO [Store.TourStep]
loadTourFor conn root mode = do
  known <- Store.tourSubjects conn (T.pack root)
  spellings <- Git.sameCommitSubjects root mode known
  firstTour conn (T.pack root) spellings

firstTour :: SQLite.Connection -> T.Text -> [T.Text] -> IO [Store.TourStep]
firstTour conn repo spellings =
  case spellings of
    [] -> pure []
    (s : rest) -> do
      steps <- Store.loadTour conn repo s
      if null steps then firstTour conn repo rest else pure steps

recordView :: SQLite.Connection -> FilePath -> Git.ReviewMode -> IO ()
recordView conn root mode = do
  tab <- Remote.workspaceTab
  Store.recordView conn (T.pack root) tab (Git.modeToText mode)

installTour :: [Store.TourStep] -> Types.St -> Types.St
installTour steps st =
  let
    keyed step = map (\k -> (k, Store.tourSeq step)) (Store.tourKeys step)
    placed = st {Types.stTour = steps, Types.stTourKeys = Map.fromList (concatMap keyed steps)}
    total = length steps
    mark i step note =
      Types.TourMark {Types.tmStop = i, Types.tmTotal = total, Types.tmTitle = Store.tourTitle step, Types.tmNote = note}
    hunkKeys pair = maybe [] DiffModel.runKeys (Verdict.runAt placed pair)
    marksFor (i, step, grp) =
      case grp of
        [] -> map (\k -> (k, mark i step (Just (Store.tourNote step)))) (Store.tourKeys step)
        (lead : rest) ->
          map (\k -> (k, mark i step (Just (Store.tourNote step)))) (hunkKeys lead)
            ++ map (\k -> (k, mark i step Nothing)) (concatMap hunkKeys rest)
    marks = concatMap marksFor (zip3 [1 ..] steps (stepGroups placed))
  in
    placed {Types.stTourMarks = Map.fromList marks}

stepGroups :: Types.St -> [[(Int, Int)]]
stepGroups st =
  let
    runs = Verdict.allRunsInOrder st
    claim seen step =
      let
        keys = Set.fromList (Store.tourKeys step)
        mine = [p | (p, r) <- runs, Set.notMember p seen, any (`Set.member` keys) (DiffModel.runKeys r)]
      in
        (Set.union seen (Set.fromList mine), mine)
  in
    snd (List.mapAccumL claim Set.empty (Types.stTour st))

tourOrder :: Types.St -> [(Int, Int)]
tourOrder = concat . stepGroups

data LeftOut = LeftOut
  { leftOutHunks :: Int
  , leftOutOf :: Int
  }

tourLeftOut :: Types.St -> Maybe LeftOut
tourLeftOut st =
  let
    total = length (Verdict.allRunsInOrder st)
    left = total - length (tourOrder st)
  in
    if null (Types.stTour st) || left <= 0
      then Nothing
      else Just LeftOut {leftOutHunks = left, leftOutOf = total}

leftOutText :: LeftOut -> T.Text
leftOutText lo =
  "leaves out " <> Types.tshow (leftOutHunks lo) <> " of " <> Types.tshow (leftOutOf lo) <> " hunks"

tourStartedText :: Types.St -> T.Text
tourStartedText st =
  "tour started \8212 "
    <> Types.tshow (length (Types.stTour st))
    <> " stops"
    <> maybe "" (\lo -> " \183 " <> leftOutText lo) (tourLeftOut st)
    <> " \183 ]/[ follow it"

tourAbsence :: Types.St -> Maybe T.Text
tourAbsence st
  | null (Types.stTour st) = Just "no tour recorded for this view \8212 :tours lists the ones kept"
  | null (tourOrder st) = Just "the tour's hunks are no longer in this view"
  | otherwise = Nothing

stepPosition :: Types.St -> (Int, Int) -> Maybe (Int, Int, Int)
stepPosition st here =
  Maybe.listToMaybe
    [ (i, j, length grp)
    | (i, grp) <- zip [0 ..] (stepGroups st)
    , Just j <- [List.elemIndex here grp]
    ]

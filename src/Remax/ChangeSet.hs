module Remax.ChangeSet
  ( ChangeSet (..)
  , changeSet
  , generatedIn
  ) where

import Data.Set qualified as Set
import Remax.Config qualified as Config
import Remax.Git qualified as Git

data ChangeSet = ChangeSet
  { csFiles :: [FilePath]
  , csGenerated :: Int
  }

changeSet :: Config.Config -> Git.ReviewMode -> FilePath -> IO ChangeSet
changeSet cfg mode root = do
  ignores <- Config.loadIgnores root
  names <-
    fmap
      (filter (not . Config.ignoredPath ignores))
      (Git.reviewFiles mode (Config.cfgUntracked cfg) root)
  generated <- generatedIn cfg mode root names
  pure
    ChangeSet
      { csFiles = filter (`Set.notMember` generated) names
      , csGenerated = Set.size generated
      }

generatedIn :: Config.Config -> Git.ReviewMode -> FilePath -> [FilePath] -> IO (Set.Set FilePath)
generatedIn cfg mode root paths =
  case Config.cfgGenerated cfg of
    Config.GeneratedLeftOut -> Git.generatedFiles (Git.sourceOf mode) root paths
    Config.GeneratedReviewed -> pure Set.empty

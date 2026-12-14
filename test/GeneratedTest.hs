{-# LANGUAGE OverloadedStrings #-}

module GeneratedTest (run) where

import Control.Monad qualified as Monad
import Data.Set qualified as Set
import Remax.ChangeSet qualified as ChangeSet
import Remax.Config qualified as Config
import Remax.Git qualified as Git
import System.Directory qualified as Directory
import System.FilePath ((</>))
import System.FilePath qualified as FilePath
import System.Process qualified as Process

run :: FilePath -> IO Bool
run root = do
  let
    repo = root </> "generated-repo"
    leftOut = Config.defaultConfig
    reviewed = Config.defaultConfig {Config.cfgGenerated = Config.GeneratedReviewed}
  Directory.createDirectoryIfMissing True repo
  git repo ["init", "-q"]
  writeAt repo ".gitattributes" "gen/** linguist-generated\nkeep/gen.hs linguist-generated=false\n"
  Monad.forM_ ["src/a.hs", "gen/client.hs", "keep/gen.hs"] (\p -> writeAt repo p "one\n")
  commitAll repo "base"
  Monad.forM_ ["src/a.hs", "gen/client.hs", "keep/gen.hs", "gen/new.hs"] (\p -> writeAt repo p "two\n")
  workLeftOut <- ChangeSet.changeSet leftOut (Git.VsRef "HEAD") repo
  workReviewed <- ChangeSet.changeSet reviewed (Git.VsRef "HEAD") repo
  commitAll repo "tip"
  writeAt repo ".gitattributes" ""
  let
    atTip = Git.AtRef (Git.RefReview {Git.rrTip = "HEAD", Git.rrBase = "HEAD~1"})
  refLeftOut <- ChangeSet.changeSet leftOut atTip repo
  let
    checks =
      [ ("generated: working tree leaves them out", Set.fromList (ChangeSet.csFiles workLeftOut) == Set.fromList ["src/a.hs", "keep/gen.hs"])
      , ("generated: working tree counts them", ChangeSet.csGenerated workLeftOut == 2)
      , ("generated: turned off reviews them", Set.fromList (ChangeSet.csFiles workReviewed) == Set.fromList ["src/a.hs", "keep/gen.hs", "gen/client.hs", "gen/new.hs"])
      , ("generated: turned off counts none", ChangeSet.csGenerated workReviewed == 0)
      , ("generated: a ref reads its own attributes", Set.fromList (ChangeSet.csFiles refLeftOut) == Set.fromList ["src/a.hs", "keep/gen.hs"] && ChangeSet.csGenerated refLeftOut == 2)
      ]
  Monad.forM_ checks $ \(name, ok) -> Monad.unless ok (putStrLn ("FAILED: " <> name))
  pure (all snd checks)

writeAt :: FilePath -> FilePath -> String -> IO ()
writeAt repo path body = do
  Directory.createDirectoryIfMissing True (FilePath.takeDirectory (repo </> path))
  writeFile (repo </> path) body

commitAll :: FilePath -> String -> IO ()
commitAll repo message = do
  git repo ["add", "-A"]
  git repo ["-c", "user.name=remax", "-c", "user.email=remax@example.com", "commit", "-q", "-m", message]

git :: FilePath -> [String] -> IO ()
git repo args =
  Process.callProcess "git" (["-C", repo] ++ args)

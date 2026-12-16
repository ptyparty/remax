{-# LANGUAGE OverloadedStrings #-}

module Remax.Git
  ( ReviewMode (..)
  , RefReview (..)
  , PullRequest (..)
  , Editing (..)
  , PullLocal (..)
  , TreeState (..)
  , pullLocal
  , pullHeadRef
  , Snapshot (..)
  , snapshotWorkingTree
  , snapshotRefFor
  , isSnapshotRef
  , dropSnapshot
  , pullBaseRef
  , pullBaseTipRef
  , liveBase
  , BranchStanding (..)
  , branchStanding
  , Worktree (..)
  , WorktreeState (..)
  , listWorktrees
  , liveWorktrees
  , worktreesOnBranch
  , addDetachedWorktree
  , resolveUnder
  , pullAtHead
  , pushedHeadRef
  , withBase
  , Subject (..)
  , subjectOf
  , FileSource (..)
  , sourceOf
  , isWorkingTreeMode
  , Writable
  , writable
  , subjectPlace
  , subjectText
  , sameCommitSubjects
  , modeLabel
  , modeToText
  , modeFromText
  , readCount
  , repoRoot
  , changedFiles
  , reviewFiles
  , baseLines
  , baseLinesWith
  , Renames
  , renamesFor
  , RefContent (..)
  , refContent
  , writeBlob
  , blobContent
  , looksBinary
  , refExists
  , readFileOr
  , mainlineRef
  , branchRoot
  , branchRootOf
  , RefBase (..)
  , refBaseFor
  , trackedChanges
  , pullLabel
  , hasStagedChanges
  , FileScope (..)
  , buildOutputDirs
  , listFiles
  , listFilesUnder
  , isIgnored
  , generatedFiles
  , isTracked
  , listRefs
  , childRepos
  , PathChange (..)
  , PathStat (..)
  , pathChangeLetter
  , pathStats
  , RebaseStatus (..)
  , RebaseStop (..)
  , rebaseConflicted
  , rebaseProgress
  , rebaseStatus
  , RebasePlace (..)
  , rebasePlaceOf
  , rebaseToEdit
  , markTodoEdit
  , isAncestor
  , commitBody
  , CommitUnderReview (..)
  , commitUnderReview
  , setStoppedCommitMessage
  , commitMessage
  , gitStateWatchDirs
  , headCommit
  , commitAt
  , resolveFull
  , commitParents
  , resolveShort
  , isSymbolicRef
  , emptyTreeRef
  , pickableRefs
  , recentCommits
  , CitedCommit (..)
  , PushState (..)
  , citableCommits
  , branchCommits
  , currentBranch
  , localBranches
  , runGit
  ) where

import Control.Exception qualified as Exception
import Data.ByteString qualified as BS
import Data.Char qualified as Char
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error qualified as TEE
import Data.Text.Read qualified as TR
import System.Directory qualified as Directory
import System.Environment qualified as Env
import System.Exit qualified as Exit
import System.FilePath ((</>))
import System.FilePath qualified as FilePath
import System.IO qualified as SysIO
import System.IO.Error qualified as IOError
import System.Process qualified as Process

-- What is reviewed against what. The buffer on screen is the working
-- file (that is what editing edits) in every mode but AtRef and a
-- read-only AtPull, where it is the file as the ref holds it and nothing
-- can be edited; the mode picks the base side of the diff:
--   VsRef ref — everything different from ref in tracked files
--               ("HEAD" is the classic uncommitted review; a merge-base
--               gives the whole-branch review)
--   VsIndex   — only what is not staged yet
--   Untracked — new files, reviewed as pure additions
data ReviewMode = VsRef T.Text | VsIndex | Untracked | AtRef RefReview | AtPull PullRequest Editing
  deriving (Eq, Show)

data RefReview = RefReview
  { rrTip :: T.Text
  , rrBase :: T.Text
  }
  deriving (Eq, Show)

data PullRequest = PullRequest
  { prNumber :: Int
  , prRepo :: T.Text
  , prHeadBranch :: T.Text
  , prBaseBranch :: T.Text
  , prTip :: T.Text
  , prBase :: T.Text
  }
  deriving (Eq, Show)

data Editing = ReadOnly | Checkout
  deriving (Eq, Show)

pullHeadRef :: Int -> T.Text
pullHeadRef n = "refs/remax/pull/" <> T.pack (show n) <> "/head"

pullBaseRef :: Int -> T.Text
pullBaseRef n = "refs/remax/pull/" <> T.pack (show n) <> "/base"

pullBaseTipRef :: Int -> T.Text
pullBaseTipRef n = "refs/remax/pull/" <> T.pack (show n) <> "/base-tip"

snapshotPrefix :: T.Text
snapshotPrefix = "refs/remax/snapshot/"

snapshotRefFor :: T.Text -> T.Text
snapshotRefFor slug = snapshotPrefix <> slug

isSnapshotRef :: T.Text -> Bool
isSnapshotRef = T.isPrefixOf snapshotPrefix

data Snapshot = Snapshot
  { snapshotRef :: T.Text
  , snapshotBase :: T.Text
  }

snapshotWorkingTree :: FilePath -> T.Text -> IO (Either T.Text Snapshot)
snapshotWorkingTree root slug = do
  let
    ref = snapshotRefFor slug
  named <- gitOutput [] root ["check-ref-format", T.unpack ref]
  base <- gitOutput [] root ["rev-parse", "HEAD"]
  case (named, base) of
    (Left _, _) -> pure (Left ("can't name a snapshot " <> slug))
    (_, Left _) -> pure (Left "a snapshot sits on a commit, and this checkout has none yet")
    (Right _, Right sha) -> do
      tree <- snapshotTree root
      case tree of
        Left err -> pure (Left err)
        Right treeSha -> do
          made <- gitOutput snapshotAuthor root ["commit-tree", T.unpack treeSha, "-p", T.unpack sha, "-m", "remax snapshot " ++ T.unpack slug]
          stored <- either (pure . Left) (\commit -> gitOutput [] root ["update-ref", T.unpack ref, T.unpack commit]) made
          pure (fmap (const Snapshot {snapshotRef = ref, snapshotBase = sha}) stored)

dropSnapshot :: FilePath -> T.Text -> IO (Either T.Text ())
dropSnapshot root ref
  | isSnapshotRef ref = fmap (fmap (const ())) (gitOutput [] root ["update-ref", "-d", T.unpack ref])
  | otherwise = pure (Right ())

snapshotTree :: FilePath -> IO (Either T.Text T.Text)
snapshotTree root = do
  index <- gitPathOf root "index"
  case index of
    Nothing -> pure (Left "can't find this checkout's git directory")
    Just indexPath -> do
      made <- IOError.tryIOError (scratchIndex indexPath)
      case made of
        Left err -> pure (Left ("can't make a scratch index: " <> T.pack (show err)))
        Right scratch -> do
          let
            scratchEnv = [("GIT_INDEX_FILE", scratch)]
          added <- gitOutput scratchEnv root ["add", "-A"]
          tree <- either (pure . Left) (const (gitOutput scratchEnv root ["write-tree"])) added
          _ <- IOError.tryIOError (Directory.removeFile scratch)
          pure tree

scratchIndex :: FilePath -> IO FilePath
scratchIndex indexPath = do
  (scratch, handle) <- SysIO.openTempFile (FilePath.takeDirectory indexPath) "remax-snapshot.index"
  SysIO.hClose handle
  hasIndex <- Directory.doesFileExist indexPath
  if hasIndex then Directory.copyFile indexPath scratch else Directory.removeFile scratch
  pure scratch

snapshotAuthor :: [(String, String)]
snapshotAuthor =
  [ ("GIT_AUTHOR_NAME", "remax")
  , ("GIT_AUTHOR_EMAIL", "remax@localhost")
  , ("GIT_COMMITTER_NAME", "remax")
  , ("GIT_COMMITTER_EMAIL", "remax@localhost")
  ]

liveBase :: FilePath -> PullRequest -> IO (Maybe T.Text)
liveBase root pr = do
  let
    n = prNumber pr
  haveTip <- refExists root (pullBaseTipRef n)
  let
    against = if haveTip then pullBaseTipRef n else pullBaseRef n
  (code, out, _) <-
    Process.readProcessWithExitCode "git" ["-C", root, "merge-base", "HEAD", T.unpack against] ""
  pure $ case (code, T.strip (T.pack out)) of
    (Exit.ExitSuccess, sha) | not (T.null sha) -> Just sha
    _ -> Nothing

data BranchStanding
  = OnBranch
  | RebasingBranch RebaseStatus
  | OffBranch (Maybe RebaseStatus)
  deriving (Eq, Show)

branchStanding :: FilePath -> PullRequest -> IO BranchStanding
branchStanding root pr = do
  rebase <- rebaseStatus root
  case rebase of
    Just rb
      | rebaseBranch rb == Just (prHeadBranch pr) -> pure (RebasingBranch rb)
      | otherwise -> pure (OffBranch (Just rb))
    Nothing -> do
      branch <- currentBranch root
      pure (if branch == Just (prHeadBranch pr) then OnBranch else OffBranch Nothing)

data Worktree = Worktree
  { wtPath :: FilePath
  , wtBranch :: Maybe T.Text
  , wtState :: WorktreeState
  }
  deriving (Eq, Show)

data WorktreeState = WorktreeLive | WorktreePrunable
  deriving (Eq, Show)

liveWorktrees :: FilePath -> IO [Worktree]
liveWorktrees root = fmap (filter ((== WorktreeLive) . wtState)) (listWorktrees root)

listWorktrees :: FilePath -> IO [Worktree]
listWorktrees root = do
  (code, out, _) <-
    Process.readProcessWithExitCode "git" ["-C", root, "worktree", "list", "--porcelain"] ""
  let
    stanzas = filter (not . null) (splitBlank (T.lines (T.pack out)))
    field key stanza = Maybe.listToMaybe (Maybe.mapMaybe (T.stripPrefix (key <> " ")) stanza)
    one stanza = do
      path <- field "worktree" stanza
      Just
        Worktree
          { wtPath = T.unpack path
          , wtBranch = T.stripPrefix "refs/heads/" =<< field "branch" stanza
          , wtState = if any (T.isPrefixOf "prunable") stanza then WorktreePrunable else WorktreeLive
          }
  pure $ case code of
    Exit.ExitSuccess -> Maybe.mapMaybe one stanzas
    Exit.ExitFailure _ -> []

splitBlank :: [T.Text] -> [[T.Text]]
splitBlank ls =
  case break T.null ls of
    (stanza, []) -> [stanza]
    (stanza, _ : rest) -> stanza : splitBlank rest

worktreesOnBranch :: FilePath -> PullRequest -> IO [FilePath]
worktreesOnBranch root pr = do
  found <- liveWorktrees root
  let
    holds wt = do
      standing <- branchStanding (wtPath wt) pr
      pure $ case standing of
        OffBranch _ -> []
        _ -> [wtPath wt]
  fmap concat (mapM holds found)

addDetachedWorktree :: FilePath -> FilePath -> T.Text -> IO (Either T.Text ())
addDetachedWorktree root path ref = do
  _ <- Process.readProcessWithExitCode "git" ["-C", root, "worktree", "prune"] ""
  (code, _, err) <-
    Process.readProcessWithExitCode "git" ["-C", root, "worktree", "add", "--detach", path, T.unpack ref] ""
  pure $ case code of
    Exit.ExitSuccess -> Right ()
    Exit.ExitFailure _ -> Left (T.strip (T.pack err))

resolveUnder :: FilePath -> FilePath -> FilePath
resolveUnder root given =
  let
    joined = FilePath.normalise (if FilePath.isAbsolute given then given else root </> given)
    step acc part =
      case part of
        "." -> acc
        ".." -> if length acc > 1 then init acc else acc
        _ -> acc ++ [part]
  in
    FilePath.joinPath (foldl step [] (FilePath.splitDirectories joined))

pullAtHead :: PullRequest -> PullRequest
pullAtHead pr = pr {prTip = pullHeadRef (prNumber pr), prBase = pullBaseRef (prNumber pr)}

pushedHeadRef :: Int -> T.Text -> T.Text
pushedHeadRef n sha = "refs/remax/pull/" <> T.pack (show n) <> "/pushed/" <> sha

withBase :: T.Text -> ReviewMode -> ReviewMode
withBase base mode =
  case mode of
    AtRef rr -> AtRef rr {rrBase = base}
    AtPull pr editing -> AtPull pr {prBase = base} editing
    _ -> VsRef base

data Subject = WorkingTree | Ref T.Text | Pull PullRequest Editing
  deriving (Eq, Show)

subjectOf :: ReviewMode -> Subject
subjectOf mode =
  case mode of
    AtRef rr -> Ref (rrTip rr)
    AtPull pr editing -> Pull pr editing
    _ -> WorkingTree

data FileSource = FromWorkingTree | FromRef T.Text
  deriving (Eq, Show)

sourceOf :: ReviewMode -> FileSource
sourceOf mode =
  case subjectOf mode of
    WorkingTree -> FromWorkingTree
    Ref tip -> FromRef tip
    Pull pr ReadOnly -> FromRef (prTip pr)
    Pull _ Checkout -> FromWorkingTree

isWorkingTreeMode :: ReviewMode -> Bool
isWorkingTreeMode mode = sourceOf mode == FromWorkingTree

diffView :: ReviewMode -> ReviewMode
diffView mode =
  case mode of
    AtPull pr ReadOnly -> AtRef (RefReview {rrTip = prTip pr, rrBase = prBase pr})
    AtPull pr Checkout -> VsRef (prBase pr)
    _ -> mode

data Writable = Writable

writable :: ReviewMode -> Either T.Text Writable
writable mode =
  case (subjectOf mode, sourceOf mode) of
    (Pull pr _, FromRef _) -> Left (pullLabel pr)
    (_, FromRef tip) -> Left tip
    (_, FromWorkingTree) -> Right Writable

subjectPlace :: ReviewMode -> FilePath -> IO (Maybe T.Text, Maybe (T.Text, T.Text))
subjectPlace mode root =
  case (subjectOf mode, sourceOf mode) of
    (Pull pr ReadOnly, _) -> do
      at <- commitAt root (prTip pr)
      pure (Just (prHeadBranch pr), at)
    (_, FromWorkingTree) -> do
      branch <- currentBranch root
      tip <- headCommit root
      pure (branch, tip)
    (_, FromRef tip) -> do
      at <- commitAt root tip
      pure (Just tip, at)

subjectText :: ReviewMode -> T.Text
subjectText mode =
  case subjectOf mode of
    WorkingTree -> "worktree"
    Ref tip -> tip
    Pull pr _ -> "pull/" <> T.pack (show (prNumber pr))

modeToText :: ReviewMode -> T.Text
modeToText mode =
  case mode of
    VsRef ref -> "vs " <> ref
    VsIndex -> "unstaged"
    Untracked -> "untracked"
    AtRef rr -> "at " <> rrTip rr <> " vs " <> rrBase rr
    AtPull pr editing ->
      T.unwords
        [ "pull"
        , prRepo pr
        , T.pack (show (prNumber pr))
        , prHeadBranch pr
        , prBaseBranch pr
        , prTip pr
        , prBase pr
        , editingText editing
        ]

modeFromText :: T.Text -> Maybe ReviewMode
modeFromText t =
  case T.words t of
    ["vs", ref] -> Just (VsRef ref)
    ["unstaged"] -> Just VsIndex
    ["untracked"] -> Just Untracked
    ["at", tip, "vs", base] -> Just (AtRef (RefReview {rrTip = tip, rrBase = base}))
    ["pull", repo, numText, headBranch, baseBranch, tip, base, editText] -> do
      n <- readCount numText
      editing <- editingFromText editText
      Just
        ( AtPull
            PullRequest
              { prNumber = n
              , prRepo = repo
              , prHeadBranch = headBranch
              , prBaseBranch = baseBranch
              , prTip = tip
              , prBase = base
              }
            editing
        )
    _ -> Nothing

editingText :: Editing -> T.Text
editingText editing =
  case editing of
    ReadOnly -> "review"
    Checkout -> "edit"

editingFromText :: T.Text -> Maybe Editing
editingFromText t =
  case t of
    "review" -> Just ReadOnly
    "edit" -> Just Checkout
    _ -> Nothing

pullLabel :: PullRequest -> T.Text
pullLabel pr = "PR #" <> T.pack (show (prNumber pr))

modeLabel :: ReviewMode -> T.Text
modeLabel mode =
  case mode of
    VsRef "HEAD" -> "uncommitted"
    VsRef ref -> "vs " <> ref
    VsIndex -> "unstaged"
    Untracked -> "untracked"
    AtRef rr
      | rrBase rr == emptyTreeRef -> tipLabel (rrTip rr) <> " vs nothing"
      | isSnapshotRef (rrTip rr) -> tipLabel (rrTip rr) <> " vs " <> T.take 10 (rrBase rr)
      | otherwise -> tipLabel (rrTip rr) <> " vs " <> rrBase rr
    AtPull pr editing -> pullLabel pr <> " " <> editingText editing

tipLabel :: T.Text -> T.Text
tipLabel tip =
  maybe tip ("snapshot " <>) (T.stripPrefix snapshotPrefix tip)

repoRoot :: IO (Maybe FilePath)
repoRoot = do
  (code, out, _) <-
    Process.readProcessWithExitCode "git" ["rev-parse", "--show-toplevel"] ""
  pure $ case code of
    Exit.ExitSuccess -> Just (T.unpack (T.strip (T.pack out)))
    Exit.ExitFailure _ -> Nothing

-- Every path the change set covers, deletions included: a file that was
-- removed is a change like any other and has to be reviewable, so no
-- --diff-filter culls it here. Its working copy is gone, which the
-- loader recognizes and reviews as an all-removed file.
changedFiles :: ReviewMode -> FilePath -> IO [FilePath]
changedFiles mode root = do
  let
    args = case diffView mode of
      VsRef ref ->
        ["-C", root, "diff", "--name-only", "--no-color", T.unpack ref]
      VsIndex ->
        ["-C", root, "diff", "--name-only", "--no-color"]
      Untracked ->
        ["-C", root, "ls-files", "--others", "--exclude-standard"]
      AtRef rr ->
        ["-C", root, "diff", "-M", "--name-only", "--no-color", T.unpack (rrBase rr), T.unpack (rrTip rr)]
      AtPull _ _ -> []
  (code, out, _) <- Process.readProcessWithExitCode "git" args ""
  pure $ case code of
    Exit.ExitSuccess -> filter (not . null) (lines out)
    Exit.ExitFailure _ -> []

-- The files a review puts on screen: what git reports as changed, plus
-- the ones that are new.
--
-- Deliberately not folded into changedFiles, because one caller must not
-- have it. amendHead folds that list into a commit, and sweeping a
-- brand-new scratch file into an amend is not something a review tool
-- should do quietly.
--
-- New files need nothing else to render: baseLines answers [] when git
-- cannot find the path, so one reviews as a pure addition, which is what
-- Untracked mode has always shown.
reviewFiles :: ReviewMode -> Bool -> FilePath -> IO [FilePath]
reviewFiles mode withNew root = do
  changed <- changedFiles mode root
  let
    -- Untracked mode is already nothing but new files
    wanted = withNew && mode /= Untracked && sourceOf mode == FromWorkingTree
  if not wanted
    then pure changed
    else do
      new <- untrackedFiles root
      let
        known = Set.fromList changed
      -- changed first, so a review opens where it did before and the new
      -- ones arrive after rather than shuffling the file order
      pure (changed ++ filter (`Set.notMember` known) new)

-- The base copy of one file. A file with no base copy (new file, or the
-- ref side is missing) reviews against nothing.
baseLines :: ReviewMode -> FilePath -> FilePath -> IO [T.Text]
baseLines = baseLinesWith RenamesUnasked

data Renames = RenamesOf (Map.Map FilePath FilePath) | RenamesUnasked

renamesFor :: ReviewMode -> FilePath -> IO Renames
renamesFor mode root = fmap RenamesOf (renameMap (diffView mode) root)

baseLinesWith :: Renames -> ReviewMode -> FilePath -> FilePath -> IO [T.Text]
baseLinesWith renames mode root path =
  case diffView mode of
    Untracked -> pure []
    viewed -> do
      atPath <- baseCopy viewed root path
      case atPath of
        Just ls -> pure ls
        Nothing -> do
          from <- case renames of
            RenamesOf known -> pure (Map.lookup path known)
            RenamesUnasked -> renameSource viewed root path
          case from of
            Nothing -> pure []
            Just old -> fmap (Maybe.fromMaybe []) (baseCopy viewed root old)

baseCopy :: ReviewMode -> FilePath -> FilePath -> IO (Maybe [T.Text])
baseCopy viewed root path = do
  let
    ref = case viewed of
      VsRef r -> T.unpack r ++ ":"
      AtRef rr -> T.unpack (rrBase rr) ++ ":"
      _ -> ":"
  (code, out, _) <-
    Process.readProcessWithExitCode "git" ["-C", root, "show", ref ++ path] ""
  pure $ case code of
    Exit.ExitSuccess -> Just (T.lines (T.pack out))
    Exit.ExitFailure _ -> Nothing

renameSource :: ReviewMode -> FilePath -> FilePath -> IO (Maybe FilePath)
renameSource viewed root path =
  case viewed of
    VsRef _ -> do
      tracked <- isTracked root path
      if tracked then fmap (Map.lookup path) (renameMap viewed root) else pure Nothing
    _ -> fmap (Map.lookup path) (renameMap viewed root)

renameMap :: ReviewMode -> FilePath -> IO (Map.Map FilePath FilePath)
renameMap viewed root =
  let
    refArgs = case viewed of
      AtRef rr -> Just [T.unpack (rrBase rr), T.unpack (rrTip rr)]
      VsRef ref -> Just [T.unpack ref]
      _ -> Nothing
    renamedOld change = case change of
      PathRenamed old -> Just old
      _ -> Nothing
  in
    case refArgs of
      Nothing -> pure Map.empty
      Just args -> do
        (code, out, _) <-
          Process.readProcessWithExitCode
            "git"
            (["-C", root, "diff", "-M", "--name-status", "-z", "--diff-filter=R"] ++ args)
            ""
        pure $ case code of
          Exit.ExitSuccess -> Map.mapMaybe renamedOld (parseNameStatus (nulFields (T.pack out)))
          Exit.ExitFailure _ -> Map.empty

data RefContent = RefBinary | RefText [T.Text]
  deriving (Eq, Show)

refContent :: FilePath -> T.Text -> FilePath -> IO (Maybe RefContent)
refContent root ref path = gitContent ["-C", root, "show", T.unpack ref ++ ":" ++ path]

blobContent :: FilePath -> T.Text -> IO (Maybe RefContent)
blobContent root oid = gitContent ["-C", root, "cat-file", "blob", T.unpack oid]

writeBlob :: FilePath -> [T.Text] -> IO (Maybe T.Text)
writeBlob root ls = do
  got <- Exception.try (hashObject root (TE.encodeUtf8 (T.unlines ls))) :: IO (Either Exception.IOException (Exit.ExitCode, BS.ByteString))
  pure $ case got of
    Right (Exit.ExitSuccess, out) -> objectId (T.strip (TE.decodeUtf8With TEE.lenientDecode out))
    _ -> Nothing

objectId :: T.Text -> Maybe T.Text
objectId t =
  if T.length t `elem` [40, 64] && T.all Char.isHexDigit t
    then Just t
    else Nothing

hashObject :: FilePath -> BS.ByteString -> IO (Exit.ExitCode, BS.ByteString)
hashObject root bytes = gitBytes ["-C", root, "hash-object", "-w", "--stdin"] (Just bytes)

gitBytes :: [String] -> Maybe BS.ByteString -> IO (Exit.ExitCode, BS.ByteString)
gitBytes args input =
  SysIO.withFile "/dev/null" SysIO.WriteMode $ \devNull -> do
    (mIn, mOut, _, ph) <-
      Process.createProcess
        (Process.proc "git" args)
          { Process.std_in = maybe Process.Inherit (const Process.CreatePipe) input
          , Process.std_out = Process.CreatePipe
          , Process.std_err = Process.UseHandle devNull
          }
    fed <- Exception.try (mapM_ (\(h, bytes) -> BS.hPut h bytes >> SysIO.hClose h) ((,) <$> mIn <*> input)) :: IO (Either Exception.IOException ())
    out <- maybe (pure BS.empty) BS.hGetContents mOut
    code <- Process.waitForProcess ph
    pure (either (const (Exit.ExitFailure 1)) (const code) fed, out)

gitContent :: [String] -> IO (Maybe RefContent)
gitContent args = do
  (code, bytes) <- gitBytes args Nothing
  pure $ case code of
    Exit.ExitFailure _ -> Nothing
    Exit.ExitSuccess
      | BS.elem 0 (BS.take 8000 bytes) -> Just RefBinary
      | otherwise -> Just (RefText (T.lines (TE.decodeUtf8With TEE.lenientDecode bytes)))

-- NUL in the first 8k is the same heuristic git uses. Only those 8k are
-- read: the caller reads the whole file straight afterwards, and pulling
-- forty megabytes off disk to look at the first page of it is a cost the
-- largest files paid twice.
looksBinary :: FilePath -> FilePath -> IO Bool
looksBinary root path =
  SysIO.withFile (root </> path) SysIO.ReadMode $ \h -> do
    bytes <- BS.hGet h 8000
    pure (BS.elem 0 bytes)

-- Whether a listing stops at the files git is willing to talk about, or
-- takes in the ignored ones too. Browsing is not reviewing: a build
-- directory has no business in the change set, and every so often it is
-- exactly the file you need to open.
data FileScope = VisibleFiles | AllFiles
  deriving (Eq, Show)

-- Everything the repository considers a file worth seeing: tracked plus
-- untracked-unignored — the fuzzy finder's haystack. Under AllFiles the
-- exclusions come off and the ignored files come with it.
-- Directories that hold build output rather than anything anybody wrote.
--
-- Only ever applied to untracked files, where gitignore rules apply, so
-- a project that genuinely keeps source in one of these still has it
-- listed — git reports tracked files whatever the exclusions say.
buildOutputDirs :: [String]
buildOutputDirs =
  [ ".git/"
  , ".stack-work/"
  , "dist-newstyle/"
  , "node_modules/"
  , ".spago/"
  , "target/"
  , ".venv/"
  , "__pycache__/"
  ]

listFiles :: FileScope -> FilePath -> IO [FilePath]
listFiles scope root = listFilesUnder scope root []

listFilesUnder :: FileScope -> FilePath -> [FilePath] -> IO [FilePath]
listFilesUnder scope root paths = do
  let
    within = case paths of
      [] -> []
      _ -> "--" : paths
    excluding = case scope of
      VisibleFiles -> ["--exclude-standard"]
      -- Showing the ignored files is for finding the ones somebody might
      -- open — a .env, a local config, something generated worth a look —
      -- and not for enumerating a build directory. In a real checkout
      -- that is the difference between twenty-six thousand paths and
      -- three hundred and forty thousand, and git never descends into
      -- them rather than listing them for us to throw away.
      AllFiles -> concatMap (\d -> ["-x", d]) buildOutputDirs
  (code, out, _) <-
    Process.readProcessWithExitCode
      "git"
      (["-C", root, "ls-files", "--cached", "--others"] ++ excluding ++ within)
      ""
  pure $ case code of
    Exit.ExitSuccess -> filter (not . null) (lines out)
    Exit.ExitFailure _ -> []

-- Whether git has this path in the index — for a directory, whether it
-- holds anything git knows about. It decides whether a move or a removal
-- goes through git or straight to the filesystem: a tracked rename told
-- to git stays a rename, while the same move done behind its back reads
-- as an unrelated delete and add until someone stages it.
isTracked :: FilePath -> FilePath -> IO Bool
isTracked root path = do
  (code, out, _) <-
    Process.readProcessWithExitCode "git" ["-C", root, "ls-files", "--", path] ""
  pure $ case code of
    Exit.ExitSuccess -> any (not . null) (lines out)
    Exit.ExitFailure _ -> False

isIgnored :: FilePath -> FilePath -> IO Bool
isIgnored root path = do
  (code, _, _) <-
    Process.readProcessWithExitCode
      "git"
      ["-C", root, "check-ignore", "-q", "--", path]
      ""
  pure (code == Exit.ExitSuccess)

generatedFiles :: FileSource -> FilePath -> [FilePath] -> IO (Set.Set FilePath)
generatedFiles source root paths =
  if null paths
    then pure Set.empty
    else do
      atSource <- case source of
        FromWorkingTree -> pure Nothing
        FromRef tip -> checkGenerated root ["--source", T.unpack tip] paths
      case atSource of
        Just found -> pure found
        Nothing -> fmap (Maybe.fromMaybe Set.empty) (checkGenerated root [] paths)

checkGenerated :: FilePath -> [String] -> [FilePath] -> IO (Maybe (Set.Set FilePath))
checkGenerated root sourceArgs paths = do
  let
    args = ["-C", root, "check-attr", "-z", "--stdin"] ++ sourceArgs ++ ["linguist-generated"]
  (code, out, _) <-
    Process.readProcessWithExitCode "git" args (concatMap (++ "\0") paths)
  pure $ case code of
    Exit.ExitSuccess -> Just (Set.fromList (markedGenerated (splitNul out)))
    Exit.ExitFailure _ -> Nothing

splitNul :: String -> [String]
splitNul raw =
  case break (== '\0') raw of
    ("", []) -> []
    (field, []) -> [field]
    (field, _ : rest) -> field : splitNul rest

markedGenerated :: [String] -> [FilePath]
markedGenerated fields =
  case fields of
    (path : _ : value : rest)
      | value `elem` ["set", "true"] -> path : markedGenerated rest
      | otherwise -> markedGenerated rest
    _ -> []

-- Short ref names for completion: local branches first, then remotes.
listRefs :: FilePath -> IO [T.Text]
listRefs root = do
  (code, out, _) <-
    Process.readProcessWithExitCode
      "git"
      [ "-C"
      , root
      , "for-each-ref"
      , "--format=%(refname:short)"
      , "refs/heads"
      , "refs/remotes"
      ]
      ""
  pure $ case code of
    Exit.ExitSuccess -> "HEAD" : filter (not . T.null) (T.lines (T.pack out))
    Exit.ExitFailure _ -> ["HEAD"]

-- Sibling repositories --------------------------------------------------------

-- Git checkouts directly beneath a directory, sorted. A story directory
-- is not itself a repository — it is a folder of them, one per repo the
-- story touches — so a session started there has to find its subjects
-- rather than refuse.
--
-- Depth one only: deeper would wander into vendored trees and build
-- directories, and the layouts this serves put the checkouts side by
-- side anyway.
childRepos :: FilePath -> IO [FilePath]
childRepos dir = do
  entries <- listDirectoryOr dir
  unreachable <- blockingMountPoints
  let
    reachable = filter (`Set.notMember` unreachable) (List.sort entries)
  found <- mapM asRepo reachable
  pure (concat found)

blockingMountPoints :: IO (Set.Set FilePath)
blockingMountPoints = do
  table <- readFileOr "" "/proc/self/mountinfo"
  let
    entry line =
      case break (== "-") (words (T.unpack line)) of
        (before, "-" : fstype : _)
          | length before >= 5 && blockingFilesystem fstype -> Just (before !! 4)
        _ -> Nothing
  pure (Set.fromList (Maybe.mapMaybe entry (T.lines table)))

blockingFilesystem :: String -> Bool
blockingFilesystem fstype =
  any (`List.isPrefixOf` fstype) ["fuse", "nfs", "cifs", "smb", "9p", "autofs", "sshfs"]

asRepo :: FilePath -> IO [FilePath]
asRepo path = do
  -- .git is a directory in a normal clone and a file in a linked
  -- worktree, which is most of what these directories hold
  isDir <- Directory.doesDirectoryExist (path </> ".git")
  isFile <- Directory.doesFileExist (path </> ".git")
  pure [path | isDir || isFile]

listDirectoryOr :: FilePath -> IO [FilePath]
listDirectoryOr dir =
  IOError.catchIOError
    (fmap (map (dir </>)) (Directory.listDirectory dir))
    (const (pure []))

-- Per-path change shape ------------------------------------------------------

-- What happened to a path, as git classifies it. A rename and a copy
-- carry where they came from, which is the whole point of asking git
-- with -M: without it a move is an unrelated delete and add.
data PathChange
  = PathAdded
  | PathModified
  | PathDeleted
  | PathRenamed FilePath
  | PathCopied FilePath
  | PathUntracked
  | PathOtherChange
  deriving (Eq, Show)

-- Counts are Nothing for a binary file, where git reports "-" rather
-- than a number, and for an untracked file, where getting a real count
-- would mean a diff against /dev/null per file.
data PathStat = PathStat
  { psChange :: PathChange
  , psCounts :: Maybe (Int, Int)
  }
  deriving (Eq, Show)

pathChangeLetter :: PathChange -> T.Text
pathChangeLetter change =
  case change of
    PathAdded -> "A"
    PathModified -> "M"
    PathDeleted -> "D"
    PathRenamed _ -> "R"
    PathCopied _ -> "C"
    PathUntracked -> "?"
    PathOtherChange -> "\183"

-- Status and line counts for every path the mode considers changed, plus
-- the untracked files, which no diff reports.
--
-- Two calls, both -z: without it a rename comes back brace-compressed as
-- "src/{Old.hs => New.hs}", which is miserable to parse. With -z a
-- rename is instead a token followed by two NUL-separated paths, in both
-- formats:
--
--   --name-status  "R100\0src/Old.hs\0src/New.hs\0"
--   --numstat      "4\t2\t\0src/Old.hs\0src/New.hs\0"   (empty path field)
pathStats :: ReviewMode -> FilePath -> IO (Map.Map FilePath PathStat)
pathStats mode root = do
  others <- untrackedFiles root
  let
    untracked =
      Map.fromList (map (\p -> (p, PathStat PathUntracked Nothing)) others)
  case diffView mode of
    Untracked -> pure untracked
    viewed -> do
      let
        refArgs = case viewed of
          VsRef ref -> [T.unpack ref]
          AtRef rr -> [T.unpack (rrBase rr), T.unpack (rrTip rr)]
          _ -> []
        newFiles = case sourceOf mode of
          FromWorkingTree -> untracked
          FromRef _ -> Map.empty
        diffFields kind = do
          (code, out, _) <-
            Process.readProcessWithExitCode
              "git"
              (["-C", root, "diff", kind, "-M", "-z"] ++ refArgs)
              ""
          pure $ case code of
            Exit.ExitSuccess -> nulFields (T.pack out)
            Exit.ExitFailure _ -> []
      changes <- fmap parseNameStatus (diffFields "--name-status")
      counts <- fmap parseNumstat (diffFields "--numstat")
      let
        stat path change =
          PathStat change (Map.findWithDefault Nothing path counts)
      pure (Map.union (Map.mapWithKey stat changes) newFiles)

untrackedFiles :: FilePath -> IO [FilePath]
untrackedFiles root = do
  (code, out, _) <-
    Process.readProcessWithExitCode
      "git"
      ["-C", root, "ls-files", "--others", "--exclude-standard"]
      ""
  pure $ case code of
    Exit.ExitSuccess -> filter (not . null) (lines out)
    Exit.ExitFailure _ -> []

nulFields :: T.Text -> [T.Text]
nulFields = filter (not . T.null) . T.splitOn "\NUL"

parseNameStatus :: [T.Text] -> Map.Map FilePath PathChange
parseNameStatus fields =
  case fields of
    [] -> Map.empty
    (token : rest)
      | pairedToken token ->
          case rest of
            (from : to : more) ->
              Map.insert
                (T.unpack to)
                (pairedChange token (T.unpack from))
                (parseNameStatus more)
            _ -> Map.empty
      | otherwise ->
          case rest of
            (path : more) ->
              Map.insert (T.unpack path) (letterChange token) (parseNameStatus more)
            _ -> Map.empty

-- R and C are the two statuses that name a source as well as a target.
pairedToken :: T.Text -> Bool
pairedToken token = T.isPrefixOf "R" token || T.isPrefixOf "C" token

pairedChange :: T.Text -> FilePath -> PathChange
pairedChange token from =
  case T.take 1 token of
    "C" -> PathCopied from
    _ -> PathRenamed from

letterChange :: T.Text -> PathChange
letterChange token =
  case T.take 1 token of
    "A" -> PathAdded
    "M" -> PathModified
    "D" -> PathDeleted
    _ -> PathOtherChange

parseNumstat :: [T.Text] -> Map.Map FilePath (Maybe (Int, Int))
parseNumstat fields =
  case fields of
    [] -> Map.empty
    (record : rest) ->
      case T.splitOn "\t" record of
        [added, removed, path]
          | T.null path ->
              -- a rename: the paths follow as their own NUL fields
              case rest of
                (_from : to : more) ->
                  Map.insert
                    (T.unpack to)
                    (numstatCounts added removed)
                    (parseNumstat more)
                _ -> Map.empty
          | otherwise ->
              Map.insert
                (T.unpack path)
                (numstatCounts added removed)
                (parseNumstat rest)
        _ -> parseNumstat rest

-- git writes "-" for both sides of a binary file.
numstatCounts :: T.Text -> T.Text -> Maybe (Int, Int)
numstatCounts added removed = do
  a <- readCount added
  r <- readCount removed
  pure (a, r)

readCount :: T.Text -> Maybe Int
readCount t =
  case TR.decimal t of
    Right (n, rest)
      | T.null rest -> Just n
    _ -> Nothing

-- Ref probing ---------------------------------------------------------------

refExists :: FilePath -> T.Text -> IO Bool
refExists root ref = do
  (code, _, _) <-
    Process.readProcessWithExitCode
      "git"
      ["-C", root, "rev-parse", "--verify", "--quiet", T.unpack ref ++ "^{commit}"]
      ""
  pure (code == Exit.ExitSuccess)

-- The ref the repository treats as its mainline, for merge-base reviews.
mainlineRef :: FilePath -> IO (Maybe T.Text)
mainlineRef root =
  let
    go candidates =
      case candidates of
        [] -> pure Nothing
        (c : rest) -> do
          ok <- refExists root c
          if ok then pure (Just c) else go rest
  in
    go ["origin/main", "origin/master", "main", "master"]

-- Where the current branch forked from the mainline: the whole-branch
-- review base.
branchRoot :: FilePath -> IO (Either T.Text T.Text)
branchRoot root = branchRootOf root "HEAD"

branchRootOf :: FilePath -> T.Text -> IO (Either T.Text T.Text)
branchRootOf root tip = fmap (fmap forkPointSha) (forkFromMainline root tip)

data ForkPoint = ForkPoint
  { forkPointSha :: T.Text
  , forkPointBranch :: T.Text
  }

forkFromMainline :: FilePath -> T.Text -> IO (Either T.Text ForkPoint)
forkFromMainline root tip = do
  mMain <- mainlineRef root
  maybe (pure (Left "no mainline ref found (origin/main, origin/master, main, master)")) (forkFrom root tip) mMain

forkFrom :: FilePath -> T.Text -> T.Text -> IO (Either T.Text ForkPoint)
forkFrom root tip branch = do
  (code, out, err) <-
    Process.readProcessWithExitCode "git" ["-C", root, "merge-base", T.unpack tip, T.unpack branch] ""
  pure $ case code of
    Exit.ExitSuccess -> Right (ForkPoint (T.strip (T.pack out)) branch)
    Exit.ExitFailure _
      | T.null (T.strip (T.pack err)) ->
          Left (tip <> " and " <> branch <> " share no history, so " <> tip <> " has no fork point from it; pass a sha as --base to compare against that commit as it is")
      | otherwise -> Left (T.strip (T.pack err))

data RefBase = RefBase
  { refBaseCommit :: T.Text
  , refBaseForkedFrom :: Maybe T.Text
  }

refBaseFor :: FilePath -> T.Text -> Maybe T.Text -> IO (Either T.Text RefBase)
refBaseFor root tip given =
  let
    asBase = fmap (\fp -> RefBase (T.take 10 (forkPointSha fp)) (Just (forkPointBranch fp)))
  in
    case given of
      Nothing -> fmap asBase (forkFromMainline root tip)
      Just base -> do
        branch <- namesBranch root base
        if branch then fmap asBase (forkFrom root tip base) else pure (Right (RefBase base Nothing))

namesBranch :: FilePath -> T.Text -> IO Bool
namesBranch root ref = do
  (code, out, _) <-
    Process.readProcessWithExitCode "git" ["-C", root, "rev-parse", "--symbolic-full-name", T.unpack ref] ""
  let
    full = T.strip (T.pack out)
  pure (code == Exit.ExitSuccess && any (`T.isPrefixOf` full) ["refs/heads/", "refs/remotes/"])

-- Whether any tracked file differs from HEAD or the index — the guard
-- before starting a rebase.
data TreeState = CleanTree | DirtyTree
  deriving (Eq, Show)

data PullLocal = PullLocal
  { localTree :: TreeState
  , localUnpushed :: Int
  }
  deriving (Eq, Show)

pullLocal :: FilePath -> PullRequest -> IO PullLocal
pullLocal root pr = do
  dirty <- trackedChanges root
  let
    n = prNumber pr
  haveTip <- refExists root (pullBaseTipRef n)
  (code, out, _) <-
    Process.readProcessWithExitCode
      "git"
      ( ["-C", root, "rev-list", "--count", "HEAD", "^" ++ T.unpack (pullHeadRef n)]
          ++ ["^" ++ T.unpack (pullBaseTipRef n) | haveTip]
      )
      ""
  pure
    PullLocal
      { localTree = if dirty then DirtyTree else CleanTree
      , localUnpushed = case code of
          Exit.ExitSuccess -> either (const 0) fst (TR.decimal (T.pack out))
          Exit.ExitFailure _ -> 0
      }

trackedChanges :: FilePath -> IO Bool
trackedChanges root = do
  (code, out, _) <-
    Process.readProcessWithExitCode
      "git"
      ["-C", root, "status", "--porcelain", "--untracked-files=no"]
      ""
  pure $ case code of
    Exit.ExitSuccess -> not (null (filter (not . null) (lines out)))
    Exit.ExitFailure _ -> True

-- Where git actually writes its state, for the filesystem watcher: in a
-- linked worktree the root's .git is a file and index/HEAD live under
-- the main repository's .git/worktrees/<name>/, with shared refs in the
-- common dir. Watching the literal root/.git there watches nothing.
gitStateWatchDirs :: FilePath -> IO [FilePath]
gitStateWatchDirs root = do
  let
    resolve name = do
      (code, out, _) <-
        Process.readProcessWithExitCode
          "git"
          ["-C", root, "rev-parse", "--path-format=absolute", name]
          ""
      pure $ case code of
        Exit.ExitSuccess ->
          let
            path = T.unpack (T.strip (T.pack out))
          in
            if null path then [] else [path]
        Exit.ExitFailure _ -> []
  gitDir <- resolve "--git-dir"
  commonDir <- resolve "--git-common-dir"
  let
    dirs = gitDir ++ filter (`notElem` gitDir) commonDir
  pure $ case dirs of
    [] -> [root </> ".git"]
    _ -> dirs

-- Whether anything is staged — the guard before an --amend that would
-- otherwise be a pointless no-op (or an error on an empty index).
hasStagedChanges :: FilePath -> IO Bool
hasStagedChanges root = do
  (code, _, _) <-
    Process.readProcessWithExitCode
      "git"
      ["-C", root, "diff", "--cached", "--quiet"]
      ""
  pure (code /= Exit.ExitSuccess)

-- Rebase awareness ------------------------------------------------------------

-- A rebase paused mid-flight: which commit it stopped at (counting only
-- the picks, not interleaved exec lines), its subject, and what kind of
-- stop it is.
data RebaseStatus = RebaseStatus
  { rebaseStep :: Int
  , rebaseTotal :: Int
  , rebaseSha :: T.Text -- short sha of the stopped commit ("" when unknown)
  , rebaseSubject :: T.Text
  , rebaseStop :: RebaseStop
  , rebaseBranch :: Maybe T.Text
  }
  deriving (Eq, Show)

data RebaseStop
  = ConflictStop (Maybe FilePath)
  | EditStop
  | ExecStop
  deriving (Eq, Show)

rebaseConflicted :: RebaseStatus -> Bool
rebaseConflicted rb =
  case rebaseStop rb of
    ConflictStop _ -> True
    EditStop -> False
    ExecStop -> False

rebaseProgress :: RebaseStatus -> T.Text
rebaseProgress rb = T.pack (show (rebaseStep rb)) <> "/" <> T.pack (show (rebaseTotal rb))

-- Where git actually keeps a state directory, resolved by git itself: in
-- a linked worktree .git is a file and the state lives under the main
-- repository's .git/worktrees/<name>/, so a literal .git/<name> path
-- misses it.
gitStateDir :: FilePath -> String -> IO (Maybe FilePath)
gitStateDir = gitStatePath Directory.doesDirectoryExist

gitStateFile :: FilePath -> String -> IO (Maybe FilePath)
gitStateFile = gitStatePath Directory.doesFileExist

gitStatePath :: (FilePath -> IO Bool) -> FilePath -> String -> IO (Maybe FilePath)
gitStatePath exists root name = do
  found <- gitPathOf root name
  case found of
    Nothing -> pure Nothing
    Just path -> do
      present <- exists path
      pure (if present then Just path else Nothing)

gitPathOf :: FilePath -> String -> IO (Maybe FilePath)
gitPathOf root name = do
  (code, out, _) <-
    Process.readProcessWithExitCode "git" ["-C", root, "rev-parse", "--git-path", name] ""
  pure $ case code of
    Exit.ExitFailure _ -> Nothing
    Exit.ExitSuccess ->
      let
        raw = T.unpack (T.strip (T.pack out))
      in
        Just (if FilePath.isAbsolute raw then raw else root </> raw)

pickOf :: T.Text -> Maybe (T.Text, T.Text)
pickOf l =
  case T.words l of
    (verb : pickSha : rest)
      | verb `elem` ["pick", "p", "edit", "e", "reword", "r", "fixup", "f", "squash", "s"] -> Just (pickSha, T.unwords rest)
    _ -> Nothing

rebasePicks :: FilePath -> IO ([(T.Text, T.Text)], [(T.Text, T.Text)])
rebasePicks dir = do
  done <- readFileOr "" (dir </> "done")
  todo <- readFileOr "" (dir </> "git-rebase-todo")
  pure (Maybe.mapMaybe pickOf (T.lines done), Maybe.mapMaybe pickOf (T.lines todo))

data RebasePlace = StoppedAt | EarlierThanStop | LaterThanStop | NotInRebase
  deriving (Eq, Show)

rebasePlaceOf :: FilePath -> T.Text -> IO RebasePlace
rebasePlaceOf root sha = do
  mMerge <- gitStateDir root "rebase-merge"
  case mMerge of
    Nothing -> pure NotInRebase
    Just dir -> do
      (donePicks, todoPicks) <- rebasePicks dir
      let
        names (pickSha, _) = pickSha `T.isPrefixOf` sha || sha `T.isPrefixOf` pickSha
      pure $ case (reverse donePicks, any names donePicks, any names todoPicks) of
        (stopped : _, _, _) | names stopped -> StoppedAt
        (_, True, _) -> EarlierThanStop
        (_, _, True) -> LaterThanStop
        _ -> NotInRebase

isAncestor :: FilePath -> T.Text -> T.Text -> IO Bool
isAncestor root ancestor descendant = do
  (code, _, _) <-
    Process.readProcessWithExitCode "git" ["-C", root, "merge-base", "--is-ancestor", T.unpack ancestor, T.unpack descendant] ""
  pure (code == Exit.ExitSuccess)

rebaseToEdit :: Writable -> FilePath -> T.Text -> IO (Either T.Text ())
rebaseToEdit grant root sha =
  let
    marker = "sed -i -E 's/^pick (" ++ T.unpack (T.take 7 sha) ++ "[0-9a-f]*) /edit \\1 /'"
  in
    runGitWith [("GIT_SEQUENCE_EDITOR", marker)] grant root ["rebase", "-i", T.unpack sha ++ "^"]

markTodoEdit :: Writable -> FilePath -> T.Text -> IO (Either T.Text ())
markTodoEdit _ root sha = do
  mMerge <- gitStateDir root "rebase-merge"
  case mMerge of
    Nothing -> pure (Left "no rebase in progress")
    Just dir -> do
      let
        file = dir </> "git-rebase-todo"
        mark l = case pickOf l of
          Just (pickSha, _)
            | pickSha `T.isPrefixOf` sha || sha `T.isPrefixOf` pickSha -> "edit " <> T.unwords (drop 1 (T.words l))
          _ -> l
      todo <- readFileOr "" file
      res <- IOError.tryIOError (BS.writeFile file (TE.encodeUtf8 (T.unlines (map mark (T.lines todo)))))
      pure $ case res of
        Left e -> Left (T.pack (show e))
        Right () -> Right ()

rebaseStatus :: FilePath -> IO (Maybe RebaseStatus)
rebaseStatus root = do
  mMerge <- gitStateDir root "rebase-merge"
  case mMerge of
    Just dir -> do
      (donePicks, todoPicks) <- rebasePicks dir
      let
        (sha, subject) = case reverse donePicks of
          (p1 : _) -> p1
          [] -> ("", "")
      stop <- mergeBackendStop root dir
      headName <- readFileOr "" (dir </> "head-name")
      pure . Just $
        RebaseStatus
          { rebaseStep = length donePicks
          , rebaseTotal = length donePicks + length todoPicks
          , rebaseSha = sha
          , rebaseSubject = subject
          , rebaseStop = stop
          , rebaseBranch = T.stripPrefix "refs/heads/" (T.strip headName)
          }
    Nothing -> do
      -- the am-based backend (git rebase --apply, git am): no todo, just
      -- patch counters
      mApply <- gitStateDir root "rebase-apply"
      case mApply of
        Nothing -> pure Nothing
        Just dir -> do
          nextT <- readFileOr "0" (dir </> "next")
          lastT <- readFileOr "0" (dir </> "last")
          headName <- readFileOr "" (dir </> "head-name")
          let
            num t = case reads (T.unpack (T.strip t)) of
              [(n, "")] -> n
              _ -> 0
          pure . Just $
            RebaseStatus
              { rebaseStep = num nextT
              , rebaseTotal = num lastT
              , rebaseSha = ""
              , rebaseSubject = ""
              , rebaseStop = ConflictStop Nothing
              , rebaseBranch = T.stripPrefix "refs/heads/" (T.strip headName)
              }

mergeBackendStop :: FilePath -> FilePath -> IO RebaseStop
mergeBackendStop root dir = do
  mMergeMsg <- gitStateFile root "MERGE_MSG"
  case mMergeMsg of
    Just _ -> do
      let
        file = dir </> "message"
      present <- Directory.doesFileExist file
      pure (ConflictStop (if present then Just file else Nothing))
    Nothing -> do
      editing <- Directory.doesFileExist (dir </> "amend")
      pure (if editing then EditStop else ExecStop)

readFileOr :: T.Text -> FilePath -> IO T.Text
readFileOr fallback path =
  IOError.catchIOError
    (fmap (TE.decodeUtf8With TEE.lenientDecode) (BS.readFile path))
    (const (pure fallback))

-- The full message (with author and date) of one commit, for the
-- commit-under-review popup.
-- Just the message, for the buffer that edits it. commitMessage's
-- decorated form belongs in the read-only popup; amending with it writes
-- the sha, author and date into the new message.
commitBody :: FilePath -> T.Text -> IO (Either T.Text T.Text)
commitBody root ref = do
  (code, out, err) <-
    Process.readProcessWithExitCode
      "git"
      ["-C", root, "show", "-s", "--format=%B", T.unpack ref]
      ""
  pure $ case code of
    Exit.ExitSuccess -> Right (T.stripEnd (T.pack out))
    Exit.ExitFailure _ -> Left (T.strip (T.pack err))

data CommitUnderReview
  = CommitAtHead
  | CommitPending (Maybe T.Text)

commitUnderReview :: FilePath -> IO CommitUnderReview
commitUnderReview root = do
  rb <- rebaseStatus root
  case fmap rebaseStop rb of
    Just (ConflictStop mFile) -> CommitPending <$> traverse (fmap T.stripEnd . readFileOr "") mFile
    _ -> pure CommitAtHead

setStoppedCommitMessage :: Writable -> FilePath -> T.Text -> IO (Either T.Text ())
setStoppedCommitMessage _ root text = do
  mFile <- stoppedMessageFile root
  case mFile of
    Nothing -> pure (Left "the stopped commit is no longer pending — amend cancelled")
    Just file -> do
      res <- IOError.tryIOError (BS.writeFile file (TE.encodeUtf8 (text <> "\n")))
      pure $ case res of
        Left e -> Left (T.pack (show e))
        Right () -> Right ()

stoppedMessageFile :: FilePath -> IO (Maybe FilePath)
stoppedMessageFile root = do
  rb <- rebaseStatus root
  pure $ case fmap rebaseStop rb of
    Just (ConflictStop mFile) -> mFile
    _ -> Nothing

commitMessage :: FilePath -> T.Text -> IO (Either T.Text T.Text)
commitMessage root ref = do
  (code, out, err) <-
    Process.readProcessWithExitCode
      "git"
      [ "-C"
      , root
      , "show"
      , "-s"
      , "--format=commit %H%nAuthor: %an <%ae>%nDate:   %ad%n%n%B"
      , T.unpack ref
      ]
      ""
  pure $ case code of
    Exit.ExitSuccess -> Right (T.strip (T.pack out))
    Exit.ExitFailure _ -> Left (T.strip (T.pack err))

-- The short sha and subject of HEAD — during a rebase stop, that is the
-- commit under review, so verdicts can carry their commit.
-- The branch HEAD points at, or Nothing when it is detached.
currentBranch :: FilePath -> IO (Maybe T.Text)
currentBranch root = do
  (code, out, _) <-
    Process.readProcessWithExitCode
      "git"
      ["-C", root, "symbolic-ref", "--short", "-q", "HEAD"]
      ""
  pure $ case code of
    Exit.ExitFailure _ -> Nothing
    Exit.ExitSuccess ->
      case T.strip (T.pack out) of
        b
          | T.null b -> Nothing
          | otherwise -> Just b

-- Local branches, for the checkout picker: most recently committed
-- first, which is the order you tend to want them in. Carries each
-- branch's tip so the picker can say what you would be moving to.
--   (branch, how long ago, tip sha, subject)
localBranches :: FilePath -> IO [(T.Text, T.Text, T.Text, T.Text)]
localBranches root = do
  (code, out, _) <-
    Process.readProcessWithExitCode
      "git"
      [ "-C"
      , root
      , "for-each-ref"
      , "--sort=-committerdate"
      , "--format=%(refname:short)%09%(committerdate:relative)%09%(objectname:short)%09%(contents:subject)"
      , "refs/heads"
      ]
      ""
  pure $ case code of
    Exit.ExitFailure _ -> []
    Exit.ExitSuccess -> Maybe.mapMaybe fourFields (T.lines (T.pack out))

commitParents :: FilePath -> T.Text -> IO [(T.Text, T.Text)]
commitParents root ref = do
  (code, out, _) <-
    Process.readProcessWithExitCode
      "git"
      ["-C", root, "log", "-1", "--format=%P", T.unpack ref, "--"]
      ""
  case code of
    Exit.ExitFailure _ -> pure []
    Exit.ExitSuccess -> fmap Maybe.catMaybes (mapM (commitAt root) (T.words (T.pack out)))

resolveShort :: FilePath -> T.Text -> IO (Maybe T.Text)
resolveShort root ref = do
  (code, out, _) <-
    Process.readProcessWithExitCode
      "git"
      ["-C", root, "rev-parse", "--short=10", "--verify", "--quiet", T.unpack ref ++ "^{commit}"]
      ""
  pure $ case (code, T.strip (T.pack out)) of
    (Exit.ExitSuccess, sha) | not (T.null sha) -> Just sha
    _ -> Nothing

-- The spellings among the given subjects that name the view's commit:
-- the exact spelling first, then any other that resolves to the same
-- commit, so a tour posted for a sha is found by a session on the
-- branch, and the other way round. A working-tree view only matches
-- itself.
sameCommitSubjects :: FilePath -> ReviewMode -> [T.Text] -> IO [T.Text]
sameCommitSubjects root mode subjects = do
  let
    mine = subjectText mode
    others = filter (/= mine) subjects
  case subjectOf mode of
    WorkingTree -> pure [mine]
    Pull _ _ -> pure [mine]
    Ref tip -> do
      target <- resolveFull root tip
      resolved <- mapM (\s -> fmap ((,) s) (resolveFull root s)) others
      let
        same (s, r) = if Maybe.isJust r && r == target then Just s else Nothing
      pure (mine : Maybe.mapMaybe same resolved)

resolveFull :: FilePath -> T.Text -> IO (Maybe T.Text)
resolveFull root ref = do
  (code, out, _) <-
    Process.readProcessWithExitCode
      "git"
      ["-C", root, "rev-parse", "--verify", "--quiet", T.unpack ref ++ "^{commit}"]
      ""
  pure $ case (code, T.strip (T.pack out)) of
    (Exit.ExitSuccess, sha) | not (T.null sha) -> Just sha
    _ -> Nothing

isSymbolicRef :: FilePath -> T.Text -> IO Bool
isSymbolicRef root ref = do
  (code, out, _) <-
    Process.readProcessWithExitCode
      "git"
      ["-C", root, "rev-parse", "--symbolic-full-name", T.unpack ref]
      ""
  pure (code == Exit.ExitSuccess && not (T.null (T.strip (T.pack out))))

emptyTreeRef :: T.Text
emptyTreeRef = "4b825dc642cb6eb9a060e54bf8d69288fbee4904"

pickableRefs :: FilePath -> IO [(T.Text, T.Text, T.Text, T.Text)]
pickableRefs root = do
  (code, out, _) <-
    Process.readProcessWithExitCode
      "git"
      [ "-C"
      , root
      , "for-each-ref"
      , "--sort=-creatordate"
      , "--format=%(refname:short)%09%(creatordate:relative)%09%(objectname:short)%09%(contents:subject)"
      , "refs/heads"
      , "refs/remotes"
      , "refs/tags"
      ]
      ""
  pure $ case code of
    Exit.ExitFailure _ -> []
    Exit.ExitSuccess -> Maybe.mapMaybe fourFields (T.lines (T.pack out))

-- Recent history for the base picker: short sha, how long ago, subject.
-- Newest first, which is the order the picker keeps when nothing is
-- typed.
--   (short sha, how long ago, ref names, subject)
-- --first-parent, so this is the branch's own line of development going
-- back: a merge is one commit, and what it brought in stays out of the
-- list. Without it git walks every parent and sorts by date, so commits
-- authored on merged-in branches turn up interleaved with yours, reading
-- as history that isn't yours. They stay legal bases -- everything here
-- is reachable from HEAD either way -- so :base <sha> can still name one.
-- %D is git's own decoration -- "HEAD -> main, origin/main", empty when
-- nothing points here -- which is how the picker answers "where is HEAD"
-- and "which of these is a branch tip".
recentCommits :: Int -> T.Text -> FilePath -> IO [(T.Text, T.Text, T.Text, T.Text)]
recentCommits n from root = logCommits n [T.unpack from] root

branchCommits :: Int -> T.Text -> FilePath -> IO [(T.Text, T.Text, T.Text, T.Text)]
branchCommits n tip root = do
  forked <- branchRootOf root tip
  own <- case forked of
    Left _ -> pure []
    Right base -> logCommits n [T.unpack base ++ ".." ++ T.unpack tip] root
  if null own then recentCommits n tip root else pure own

logCommits :: Int -> [String] -> FilePath -> IO [(T.Text, T.Text, T.Text, T.Text)]
logCommits n revs root = do
  (code, out, _) <-
    Process.readProcessWithExitCode
      "git"
      ( [ "-C"
        , root
        , "log"
        , "--first-parent"
        , "--format=%h%x09%ar%x09%D%x09%s"
        , "-n"
        , show n
        ]
          ++ revs
          ++ ["--"]
      )
      ""
  pure $ case code of
    Exit.ExitFailure _ -> []
    Exit.ExitSuccess -> Maybe.mapMaybe fourFields (T.lines (T.pack out))

data PushState = Unpushed | OnPullHead | NoPull
  deriving (Eq, Show)

data CitedCommit = CitedCommit
  { ccSha :: T.Text
  , ccAge :: T.Text
  , ccSubject :: T.Text
  , ccPushed :: PushState
  }

{- | The commits a comment may cite: on a pull request its own commits,
marking the ones not pushed yet; otherwise the recent history.
-}
citableCommits :: Maybe PullRequest -> FilePath -> IO [CitedCommit]
citableCommits pull root =
  let
    cite pushed (sha, age, _, subject) = CitedCommit {ccSha = sha, ccAge = age, ccSubject = subject, ccPushed = pushed}
  in
    case pull of
      Nothing -> fmap (map (cite NoPull)) (recentCommits 30 "HEAD" root)
      Just pr -> do
        own <- logCommits 50 [T.unpack (prBase pr) ++ "..HEAD"] root
        unpushed <- logCommits 50 [T.unpack (pullHeadRef (prNumber pr)) ++ "..HEAD"] root
        let
          ahead = Set.fromList (map (\(sha, _, _, _) -> sha) unpushed)
          pushedOf (sha, _, _, _) = if Set.member sha ahead then Unpushed else OnPullHead
        pure (map (\c -> cite (pushedOf c) c) own)

-- Four tab-separated fields, the last keeping any tabs of its own --
-- subjects are free text.
fourFields :: T.Text -> Maybe (T.Text, T.Text, T.Text, T.Text)
fourFields line =
  case T.splitOn "\t" line of
    (a : b : c : rest)
      | not (T.null a) -> Just (a, b, c, T.intercalate "\t" rest)
    _ -> Nothing

headCommit :: FilePath -> IO (Maybe (T.Text, T.Text))
headCommit root = commitAt root "HEAD"

commitAt :: FilePath -> T.Text -> IO (Maybe (T.Text, T.Text))
commitAt root ref = do
  (code, out, _) <-
    Process.readProcessWithExitCode
      "git"
      ["-C", root, "log", "-1", "--format=%h%x09%s", T.unpack ref, "--"]
      ""
  pure $ case code of
    Exit.ExitFailure _ -> Nothing
    Exit.ExitSuccess ->
      case T.breakOn "\t" (T.strip (T.pack out)) of
        (sha, rest)
          | T.null sha -> Nothing
          | otherwise -> Just (sha, T.drop 1 rest)

-- Git actions -------------------------------------------------------------------

-- Run a git command for its effect, reporting failure as the (trimmed)
-- stderr so the UI can show it. GIT_EDITOR is forced non-interactive:
-- these run underneath a live TUI, where an editor popping up would
-- wedge the terminal.
runGit :: Writable -> FilePath -> [String] -> IO (Either T.Text ())
runGit = runGitWith []

runGitWith :: [(String, String)] -> Writable -> FilePath -> [String] -> IO (Either T.Text ())
runGitWith extra _ root args = fmap (fmap (const ())) (gitOutput extra root args)

gitOutput :: [(String, String)] -> FilePath -> [String] -> IO (Either T.Text T.Text)
gitOutput extra root args = do
  environment <- Env.getEnvironment
  let
    forced = ("GIT_EDITOR", "true") : extra
    p =
      (Process.proc "git" (["-C", root] ++ args))
        { Process.env = Just (forced ++ filter ((`notElem` map fst forced) . fst) environment)
        }
  (code, out, err) <- Process.readCreateProcessWithExitCode p ""
  pure $ case code of
    Exit.ExitSuccess -> Right (T.strip (T.pack out))
    Exit.ExitFailure _ ->
      let
        msg = T.strip (T.pack err)
      in
        Left (if T.null msg then "git " <> T.pack (unwords args) <> " failed" else msg)

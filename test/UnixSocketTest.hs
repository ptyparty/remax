{-# LANGUAGE OverloadedStrings #-}

module UnixSocketTest (run) where

import Control.Exception qualified as Exception
import Remax.Context qualified as Context
import Remax.Komux qualified as Komux
import Remax.Remote qualified as Remote
import Remax.UnixSocket qualified as UnixSocket
import System.Directory qualified as Directory
import System.Environment qualified as Env
import System.FilePath ((</>))
import System.Posix.Process qualified as Posix

run :: IO Bool
run = do
  pid <- Posix.getProcessID
  tmp <- Directory.getTemporaryDirectory
  let
    root = tmp </> ("remax-socket-test-" <> show pid)
  results <-
    Exception.bracket_
      (Directory.createDirectoryIfMissing True root)
      (Directory.removeDirectoryRecursive root)
      ( sequence
          [ checkLongestPathBinds root
          , checkOneOverIsRefused root
          , checkRemoteListenerSkipsALongPath root
          , checkContextListenerSkipsALongPath root
          , checkSendSkipsALongSocket root
          , checkKomuxTreatsALongSocketAsUnreachable root
          ]
      )
  let
    failures = map fst (filter (not . snd) results)
  mapM_ (putStrLn . ("FAILED: " <>)) failures
  putStrLn (show (length results - length failures) ++ "/" ++ show (length results) ++ " unix socket checks passed")
  pure (null failures)

checkLongestPathBinds :: FilePath -> IO (String, Bool)
checkLongestPathBinds root = do
  let
    path = socketOfLength root UnixSocket.longestPath
  bound <-
    UnixSocket.withListener path (const (pure ())) $ \listener -> do
      exists <- Directory.doesPathExist path
      let
        listening =
          case listener of
            UnixSocket.Listening -> True
            UnixSocket.NotAsked -> False
            UnixSocket.Skipped _ -> False
      pure (listening && exists)
  pure ("unix socket: a path of the longest length binds", bound)

socketOfLength :: FilePath -> Int -> FilePath
socketOfLength root len =
  let
    suffix = ".sock"
    prefix = root <> "/"
  in
    prefix <> replicate (len - length prefix - length suffix) 'x' <> suffix

checkOneOverIsRefused :: FilePath -> IO (String, Bool)
checkOneOverIsRefused root = do
  refusal <- UnixSocket.withListener (socketOfLength root (UnixSocket.longestPath + 1)) (const (pure ())) pure
  pure ("unix socket: a path one over the longest is refused", tooLong refusal)

tooLong :: UnixSocket.Listener -> Bool
tooLong listener =
  case listener of
    UnixSocket.Skipped (UnixSocket.PathTooLong _) -> True
    UnixSocket.Skipped (UnixSocket.BindFailed _) -> False
    UnixSocket.Listening -> False
    UnixSocket.NotAsked -> False

checkRemoteListenerSkipsALongPath :: FilePath -> IO (String, Bool)
checkRemoteListenerSkipsALongPath root = do
  refusal <-
    withEnv [("KOMUX_TAB_DIR", Nothing), ("XDG_RUNTIME_DIR", Just (longDir root))] $
      Remote.withListener (const (pure Remote.NotHere)) pure
  pure ("remote: a runtime dir too deep for the socket starts without it", tooLong refusal)

withEnv :: [(String, Maybe String)] -> IO a -> IO a
withEnv settings action = do
  saved <- mapM (\(name, _) -> (,) name <$> Env.lookupEnv name) settings
  Exception.bracket_ (mapM_ apply settings) (mapM_ apply saved) action

apply :: (String, Maybe String) -> IO ()
apply (name, value) =
  case value of
    Just set -> Env.setEnv name set
    Nothing -> Env.unsetEnv name

longDir :: FilePath -> FilePath
longDir root = root </> replicate UnixSocket.longestPath 'd'

checkContextListenerSkipsALongPath :: FilePath -> IO (String, Bool)
checkContextListenerSkipsALongPath root = do
  let
    handlers =
      Context.Handlers
        { Context.handlersContext = pure (Context.NoContext "unused")
        , Context.handlersKeys = pure []
        }
  refusal <-
    withEnv [("KOMUX_TAB_DIR", Just (longDir root)), ("KOMUX_PANE_ID", Just "1")] $
      Context.withListener handlers pure
  pure ("context: a tab dir too deep for the socket starts without it", tooLong refusal)

checkSendSkipsALongSocket :: FilePath -> IO (String, Bool)
checkSendSkipsALongSocket root = do
  let
    dir = longDir root </> "remax"
    stray = dir </> "1.sock"
  Directory.createDirectoryIfMissing True dir
  writeFile stray ""
  delivered <-
    withEnv [("KOMUX_TAB_DIR", Nothing), ("XDG_RUNTIME_DIR", Just (longDir root))] $
      Remote.send "noop" [root]
  kept <- Directory.doesFileExist stray
  let
    nobody =
      case delivered of
        Remote.NobodyOpen -> True
        Remote.Answered _ -> False
  pure ("remote: send passes over a socket path too long to reach, leaving it", nobody && kept)

checkKomuxTreatsALongSocketAsUnreachable :: FilePath -> IO (String, Bool)
checkKomuxTreatsALongSocketAsUnreachable root = do
  answer <- Komux.paneSession (longDir root </> "komux.sock") (Komux.PaneId 1)
  let
    unknown =
      case answer of
        Komux.PaneSessionUnknown -> True
        Komux.PaneSessionNone -> False
        Komux.PaneSessionIs _ -> False
  pure ("komux: a socket path too long to reach is unreachable", unknown)

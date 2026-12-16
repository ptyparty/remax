{-# LANGUAGE OverloadedStrings #-}

module Remax.UnixSocket
  ( SocketPath
  , TooLong (..)
  , Refusal (..)
  , Listener (..)
  , socketPath
  , longestPath
  , withListener
  , withConnection
  , renderRefusal
  , removeQuietly
  ) where

import Control.Concurrent qualified as Concurrent
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.Text qualified as T
import Network.Socket qualified as Socket
import System.Directory qualified as Directory
import System.FilePath qualified as FilePath
import System.Info qualified as SystemInfo

newtype SocketPath = SocketPath FilePath

newtype TooLong = TooLong {tooLongLength :: Int}

data Refusal
  = PathTooLong TooLong
  | BindFailed Exception.IOException

data Listener
  = Listening
  | NotAsked
  | Skipped Refusal

socketPath :: FilePath -> Either TooLong SocketPath
socketPath path =
  let
    len = length path
  in
    if len <= longestPath
      then Right (SocketPath path)
      else Left (TooLong len)

longestPath :: Int
longestPath = sunPathSize - 1

sunPathSize :: Int
sunPathSize =
  case SystemInfo.os of
    "linux" -> 108
    _ -> 104

withListener :: FilePath -> (Socket.Socket -> IO ()) -> (Listener -> IO a) -> IO a
withListener file serve action =
  case socketPath file of
    Left tooLong -> action (Skipped (PathTooLong tooLong))
    Right path -> do
      Directory.createDirectoryIfMissing True (FilePath.takeDirectory file)
      removeQuietly file
      opened <- listen path
      case opened of
        Left failure -> action (Skipped (BindFailed failure))
        Right sock ->
          Exception.bracket
            (Concurrent.forkIO (acceptLoop sock serve))
            (\loop -> Concurrent.killThread loop >> Socket.close sock >> removeQuietly file)
            (const (action Listening))

removeQuietly :: FilePath -> IO ()
removeQuietly path = Monad.void (Exception.try (Directory.removeFile path) :: IO (Either Exception.IOException ()))

listen :: SocketPath -> IO (Either Exception.IOException Socket.Socket)
listen path =
  Exception.try $
    Exception.bracketOnError
      (Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol)
      Socket.close
      ( \sock -> do
          Socket.bind sock (address path)
          Socket.listen sock 4
          pure sock
      )

address :: SocketPath -> Socket.SockAddr
address (SocketPath path) = Socket.SockAddrUnix path

acceptLoop :: Socket.Socket -> (Socket.Socket -> IO ()) -> IO ()
acceptLoop sock serve =
  Monad.forever $ do
    (conn, _) <- Socket.accept sock
    Concurrent.forkFinally (serve conn) (const (Socket.close conn))

withConnection :: SocketPath -> (Socket.Socket -> IO a) -> IO a
withConnection path use =
  Exception.bracket
    (Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol)
    Socket.close
    ( \sock -> do
        Socket.connect sock (address path)
        use sock
    )

renderRefusal :: Refusal -> T.Text
renderRefusal refusal =
  case refusal of
    PathTooLong tooLong ->
      "its socket path is "
        <> T.pack (show (tooLongLength tooLong))
        <> " characters, over the "
        <> T.pack (show longestPath)
        <> " the system allows"
    BindFailed failure -> T.pack (Exception.displayException failure)

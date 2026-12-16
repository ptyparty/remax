{-# LANGUAGE OverloadedStrings #-}

module Remax.Remote
  ( Request (..)
  , Reach (..)
  , Reply (..)
  , Delivery (..)
  , withListener
  , send
  , replyText
  , workspaceTab
  ) where

import Control.Exception qualified as Exception
import Data.ByteString qualified as BS
import Data.Either qualified as Either
import Data.Maybe qualified as Maybe
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error qualified as TEE
import Network.Socket qualified as Socket
import Network.Socket.ByteString qualified as SocketBS
import Remax.UnixSocket qualified as UnixSocket
import System.Directory qualified as Directory
import System.Environment qualified as Env
import System.FilePath ((</>))
import System.FilePath qualified as FilePath
import System.Posix.Process qualified as Posix
import System.Timeout qualified as Timeout

data Request = Request
  { rqCommand :: T.Text
  , rqRoots :: [FilePath]
  , rqReach :: Reach
  }

data Reach
  = OnScreen
  | AnywhereInStory

data Reply
  = Ran T.Text
  | Held
  | Refused T.Text
  | NotHere

data Delivery
  = Answered Reply
  | NobodyOpen

replyText :: Reply -> T.Text
replyText reply =
  case reply of
    Ran said -> said
    Held -> "held for the reviewer: they will be asked once they are free"
    Refused why -> why
    NotHere -> "no remax is open on this checkout"

workspaceTab :: IO T.Text
workspaceTab = maybe "" T.pack <$> Env.lookupEnv "KOMUX_TAB_DIR"

socketDir :: IO FilePath
socketDir = do
  tab <- Env.lookupEnv "KOMUX_TAB_DIR"
  runtime <- Env.lookupEnv "XDG_RUNTIME_DIR"
  temp <- Directory.getTemporaryDirectory
  pure $ case (tab, runtime) of
    (Just dir, _) | not (null dir) -> dir </> "remax"
    (_, Just dir) | not (null dir) -> dir </> "remax"
    _ -> temp </> "remax"

withListener :: (Request -> IO Reply) -> (UnixSocket.Listener -> IO a) -> IO a
withListener handle action = do
  dir <- socketDir
  pid <- Posix.getProcessID
  UnixSocket.withListener (dir </> (show pid <> ".sock")) (\conn -> answer conn handle) action

answer :: Socket.Socket -> (Request -> IO Reply) -> IO ()
answer conn handle = do
  raw <- receiveAll conn
  case decodeRequest raw of
    Nothing -> pure ()
    Just request -> do
      reply <- handle request
      SocketBS.sendAll conn (TE.encodeUtf8 (encodeReply reply))

send :: T.Text -> [FilePath] -> IO Delivery
send command roots = do
  dir <- socketDir
  listed <- Exception.try (Directory.listDirectory dir) :: IO (Either Exception.IOException [FilePath])
  let
    sockets = map (dir </>) (filter ((== ".sock") . FilePath.takeExtension) (Either.fromRight [] listed))
    request reach = Request {rqCommand = command, rqRoots = roots, rqReach = reach}
  onScreen <- firstAnswer (request OnScreen) sockets
  case onScreen of
    Answered _ -> pure onScreen
    NobodyOpen -> firstAnswer (request AnywhereInStory) sockets

firstAnswer :: Request -> [FilePath] -> IO Delivery
firstAnswer request sockets =
  case sockets of
    [] -> pure NobodyOpen
    (path : rest) -> do
      reply <- ask request path
      case reply of
        Just got | answered got -> pure (Answered got)
        _ -> firstAnswer request rest

answered :: Reply -> Bool
answered reply =
  case reply of
    NotHere -> False
    _ -> True

ask :: Request -> FilePath -> IO (Maybe Reply)
ask request path =
  case UnixSocket.socketPath path of
    Left _ -> pure Nothing
    Right socket -> do
      got <- Exception.try (Timeout.timeout askTimeoutUs (exchange request socket)) :: IO (Either Exception.IOException (Maybe Reply))
      case got of
        Left _ -> UnixSocket.removeQuietly path >> pure Nothing
        Right reply -> pure reply

askTimeoutUs :: Int
askTimeoutUs = 35000000

exchange :: Request -> UnixSocket.SocketPath -> IO Reply
exchange request socket =
  UnixSocket.withConnection socket $ \sock -> do
    SocketBS.sendAll sock (TE.encodeUtf8 (encodeRequest request))
    Socket.shutdown sock Socket.ShutdownSend
    raw <- receiveAll sock
    pure (Maybe.fromMaybe NotHere (decodeReply raw))

receiveAll :: Socket.Socket -> IO BS.ByteString
receiveAll sock =
  let
    go acc = do
      chunk <- SocketBS.recv sock 4096
      if BS.null chunk || sum (map BS.length acc) > maxMessage
        then pure (BS.concat (reverse acc))
        else go (chunk : acc)
  in
    go []

maxMessage :: Int
maxMessage = 65536

encodeRequest :: Request -> T.Text
encodeRequest request =
  let
    reach =
      case rqReach request of
        OnScreen -> []
        AnywhereInStory -> [storyMarker]
  in
    T.unlines (rqCommand request : reach ++ map T.pack (rqRoots request))

decodeRequest :: BS.ByteString -> Maybe Request
decodeRequest raw =
  case T.lines (TE.decodeUtf8With TEE.lenientDecode raw) of
    (command : marker : roots)
      | marker == storyMarker -> Just Request {rqCommand = command, rqRoots = map T.unpack roots, rqReach = AnywhereInStory}
    (command : roots) -> Just Request {rqCommand = command, rqRoots = map T.unpack roots, rqReach = OnScreen}
    [] -> Nothing

storyMarker :: T.Text
storyMarker = "@story"

encodeReply :: Reply -> T.Text
encodeReply reply =
  case reply of
    Ran said -> "ran\t" <> said
    Held -> "held"
    Refused why -> "refused\t" <> why
    NotHere -> "nothere"

decodeReply :: BS.ByteString -> Maybe Reply
decodeReply raw =
  let
    (tag, rest) = T.breakOn "\t" (T.strip (TE.decodeUtf8With TEE.lenientDecode raw))
    said = T.drop 1 rest
  in
    case tag of
      "ran" -> Just (Ran said)
      "held" -> Just Held
      "refused" -> Just (Refused said)
      "nothere" -> Just NotHere
      _ -> Nothing

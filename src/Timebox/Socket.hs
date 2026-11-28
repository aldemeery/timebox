{-# LANGUAGE OverloadedStrings #-}

module Timebox.Socket
  ( socketPath
  , request
  , isListening
  , serve
  ) where

import Control.Concurrent (forkIO)
import Control.Exception (IOException, bracket, bracketOnError, finally, try)
import Control.Monad (forever, unless, void)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Network.Socket
  ( Family (AF_UNIX)
  , SockAddr (SockAddrUnix)
  , Socket
  , SocketType (Stream)
  , accept
  , bind
  , close
  , connect
  , defaultProtocol
  , listen
  , socket
  , socketToHandle
  )
import System.FilePath ((</>))
import System.IO (Handle, IOMode (ReadWriteMode), hClose, hFlush, hIsEOF, hSetBinaryMode)

socketPath :: FilePath -> FilePath
socketPath runtimeDir = runtimeDir </> "timebox.sock"

request :: FilePath -> ByteString -> IO ByteString
request path line = withConnection path $ \handle -> do
  ByteString.hPut handle (line <> "\n")
  hFlush handle
  Char8.hGetLine handle

isListening :: FilePath -> IO Bool
isListening path = do
  result <- try (withConnection path (const (pure ())))
  pure $ case result of
    Right () -> True
    Left (_ :: IOException) -> False

serve :: FilePath -> IO () -> (ByteString -> IO ByteString) -> IO ()
serve path ready respond = bracket listener close $ \sock -> do
  ready
  forever $ do
    (connection, _) <- accept sock
    void (forkIO (bracket (toHandle connection) hClose talk))
  where
    listener = bracketOnError unixSocket close $ \sock -> do
      bind sock (SockAddrUnix path)
      listen sock 16
      pure sock
    talk handle = do
      eof <- hIsEOF handle
      unless eof $ do
        line <- Char8.hGetLine handle
        reply <- respond line
        ByteString.hPut handle (reply <> "\n")

withConnection :: FilePath -> (Handle -> IO a) -> IO a
withConnection path action = do
  handle <- bracketOnError unixSocket close $ \sock -> do
    connect sock (SockAddrUnix path)
    toHandle sock
  action handle `finally` hClose handle

unixSocket :: IO Socket
unixSocket = socket AF_UNIX Stream defaultProtocol

toHandle :: Socket -> IO Handle
toHandle sock = do
  handle <- socketToHandle sock ReadWriteMode
  hSetBinaryMode handle True
  pure handle

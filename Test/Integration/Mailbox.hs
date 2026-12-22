module Test.Integration.Mailbox (openMailbox, subjectsSentTo) where

import Control.Concurrent (forkIO)
import qualified Data.ByteString.Char8 as ByteString
import qualified Data.Text as Text
import IHP.Prelude
import Network.Socket
import System.Environment (setEnv)
import System.IO (Handle, IOMode (..), hClose, hFlush)
import System.IO.Unsafe (unsafePerformIO)

type Message = [ByteString]

receivedMessages :: IORef [Message]
receivedMessages = unsafePerformIO (newIORef [])
{-# NOINLINE receivedMessages #-}

openMailbox :: IO ()
openMailbox = do
  server <- socket AF_INET Stream defaultProtocol
  bind server (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  listen server 10
  port <- socketPort server
  setEnv "SMTP_HOST" "127.0.0.1"
  setEnv "SMTP_PORT" (cs (tshow port))

  _ <- forkIO $ forever do
    (connection, _) <- accept server
    forkIO (socketToHandle connection ReadWriteMode >>= receive)
  pure ()

receive :: Handle -> IO ()
receive connection = reply "220 pronto" >> converse
  where
    reply line = ByteString.hPutStr connection (line <> "\r\n") >> hFlush connection
    readLine = ByteString.filter (/= '\r') <$> ByteString.hGetLine connection

    converse = do
      command <- ByteString.takeWhile (/= ' ') <$> readLine

      case command of
        "DATA" -> do
          reply "354 envie"
          message <- readMessage
          atomicModifyIORef' receivedMessages (\messages -> (messages <> [message], ()))
          reply "250 recebido"
          converse
        "QUIT" -> reply "221 fim" >> hClose connection
        _ -> reply "250 ok" >> converse

    readMessage = do
      line <- readLine
      if line == "." then pure [] else (line :) <$> readMessage

subjectsSentTo :: Text -> IO [Text]
subjectsSentTo recipient = mapMaybe subjectOf . filter isToRecipient <$> readIORef receivedMessages
  where
    isToRecipient = any (\line -> "To:" `ByteString.isPrefixOf` line && cs recipient `ByteString.isInfixOf` line)

    subjectOf message =
      message
        |> find ("Subject:" `ByteString.isPrefixOf`)
        |> fmap (Text.strip . Text.drop 8 . cs)

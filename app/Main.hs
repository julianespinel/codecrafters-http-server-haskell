{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newMVar, putMVar, takeMVar)
import Control.Exception (SomeException (..), catch)
import Control.Monad (when)
import qualified Data.ByteString.Char8 as BC
import Lib (bindServerSocket, handleConnection)
import Network.Socket
import System.Environment (getArgs)
import System.IO (BufferMode (..), hSetBuffering, stdout)
import System.Posix.Signals (Handler (Catch), installHandler, sigINT, sigTERM)

-- Function to process command-line arguments
parseArgs :: IO (Maybe String)
parseArgs = do
  args <- getArgs
  case args of
    ["--directory", dir] -> return (Just dir)
    _ -> return Nothing

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering

  -- Parse command-line arguments
  maybeDir <- parseArgs
  case maybeDir of
    Just dir -> BC.putStrLn $ "Directory set to: " <> BC.pack dir
    Nothing -> BC.putStrLn "No directory provided or invalid arguments."

  -- Set the host and port
  let host = "127.0.0.1"
      port = "4221"
      maxQueuedConnections = 10

  -- Bind the server socket
  serverSocket <- bindServerSocket host port maxQueuedConnections
  BC.putStrLn $ "Listening on " <> BC.pack host <> ":" <> BC.pack port

  -- Create an MVar to signal when to shut down
  shutdownFlag <- newMVar False

  -- Set up signal handlers to close the socket and set the shutdown flag
  let shutdownHandler = do
        BC.putStrLn "Received termination signal. Closing server socket..."
        close serverSocket
        putMVar shutdownFlag True
        BC.putStrLn "Server socket closed. Shutting down..."

  _ <- installHandler sigINT (Catch shutdownHandler) Nothing
  _ <- installHandler sigTERM (Catch shutdownHandler) Nothing

  -- Accept connections and handle them until shutdown is signaled
  let acceptLoop = do
        shouldShutdown <- takeMVar shutdownFlag
        when (not shouldShutdown) $ do
          putMVar shutdownFlag False
          (clientSocket, clientAddr) <- accept serverSocket
          BC.putStrLn $ "Accepted connection from " <> BC.pack (show clientAddr)
          _ <- forkIO $ handleConnection clientSocket maybeDir
          acceptLoop

  -- Run the accept loop with exception handling
  catch acceptLoop $ \(SomeException _) -> BC.putStrLn "Server shutdown cleanly."

  BC.putStrLn "Server has shut down."

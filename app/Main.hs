{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (forever, when)
import qualified Data.ByteString.Char8 as BC
import Lib (bindServerSocket, handleConnection)
import Network.Socket
import System.IO (BufferMode (..), hSetBuffering, stdout)
import System.Posix.Signals (installHandler, sigINT, sigTERM, Handler(Catch))
import Control.Concurrent (forkIO, myThreadId, killThread)
import Control.Exception (catch, SomeException(..))
import Control.Concurrent.MVar (newMVar, takeMVar, putMVar, MVar)

main :: IO ()
main = do
    hSetBuffering stdout LineBuffering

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
                _ <- forkIO $ handleConnection clientSocket
                acceptLoop

    -- Run the accept loop with exception handling
    catch acceptLoop $ \e ->
        case e of
            SomeException _ -> BC.putStrLn "Server shutdown cleanly."

    BC.putStrLn "Server has shut down."

{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (forever)
import qualified Data.ByteString.Char8 as BC
import Lib (bindServerSocket, handleConnection)
import Network.Socket
import System.IO (BufferMode (..), hSetBuffering, stdout)

main :: IO ()
main = do
    hSetBuffering stdout LineBuffering

    -- Set the host and port
    let host = "127.0.0.1"
        port = "4221"
        maxQueuedConnections = 10

    -- Bind the server socket using the new function
    serverSocket <- bindServerSocket host port maxQueuedConnections
    BC.putStrLn $ "Listening on " <> BC.pack host <> ":" <> BC.pack port

    -- Accept connections and handle them forever
    forever $ do
        (clientSocket, clientAddr) <- accept serverSocket
        BC.putStrLn $ "Accepted connection from " <> BC.pack (show clientAddr)
        handleConnection clientSocket
        BC.putStrLn $ "Request handled from " <> BC.pack (show clientAddr)

        close clientSocket

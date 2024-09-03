{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (forever)
import qualified Data.ByteString.Char8 as BC
import Network.Socket
import System.IO (BufferMode (..), hSetBuffering, stdout)
import Lib (bindServerSocket)

main :: IO ()
main = do
    hSetBuffering stdout LineBuffering

    -- Set the host and port
    let host = "127.0.0.1"
        port = "4221"

    -- Bind the server socket using the new function
    serverSocket <- bindServerSocket host port

    -- Accept connections and handle them forever
    forever $ do
        (clientSocket, clientAddr) <- accept serverSocket
        BC.putStrLn $ "Accepted connection from " <> BC.pack (show clientAddr) <> "."
        -- Handle the clientSocket as needed...

        close clientSocket

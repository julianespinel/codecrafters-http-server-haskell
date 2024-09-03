{-# LANGUAGE OverloadedStrings #-}

module Lib (bindServerSocket) where

import Network.Socket
import qualified Data.ByteString.Char8 as BC

-- Function to bind the server socket to the specified host and port
bindServerSocket :: String -> String -> Int -> IO Socket
bindServerSocket host port maxQueuedConnections = do
    -- Get address information for the given host and port
    addrInfo <- getAddrInfo Nothing (Just host) (Just port)

    -- Create a socket
    let serverAddr = head addrInfo
    serverSocket <- socket (addrFamily serverAddr) Stream defaultProtocol

    -- Bind the socket to the address
    bind serverSocket $ addrAddress serverAddr
    listen serverSocket maxQueuedConnections
    return serverSocket

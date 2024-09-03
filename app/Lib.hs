{-# LANGUAGE OverloadedStrings #-}

module Lib (bindServerSocket, handleConnection) where

import Network.Socket
import Network.Socket.ByteString (sendAll)
import qualified Data.Map as Map
import Responses (HttpResponse(..), buildHttpResponse)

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


reply :: Socket -> HttpResponse -> IO ()
reply sock response = sendAll sock $ buildHttpResponse response


handleClient :: Socket -> IO ()
handleClient clientSocket = do
    let response = HttpResponse
            { protocolVersion = "HTTP/1.1"
            , statusCode = 200
            , reasonPhrase = "OK"
            , headers = Map.fromList [("Content-Type", "text/html"), ("Connection", "close")]
            , responseBody = "<html><body>Hello, World!</body></html>"
            }
handleConnection :: Socket -> IO ()
handleConnection clientSocket = do
    reply clientSocket response

{-# LANGUAGE OverloadedStrings #-}

module Lib (bindServerSocket, handleConnection) where

import qualified Data.ByteString.Char8 as BC
import Network.Socket
import Network.Socket.ByteString (recv, sendAll)
import Requests (HttpRequest (..), parseHttpRequest)
import Responses (HttpResponse (..), buildHttpResponse, createResponse)

-- Function to bind the server socket to the specified host and port
bindServerSocket :: String -> String -> Int -> IO Socket
bindServerSocket host port maxQueuedConnections = do
    addrInfo <- getAddrInfo (Just (defaultHints { addrFlags = [AI_PASSIVE] })) (Just host) (Just port)
    let serverAddr = head addrInfo
    serverSocket <- socket (addrFamily serverAddr) Stream defaultProtocol

    -- Set the SO_REUSEADDR option to reuse the address and port
    setSocketOption serverSocket ReuseAddr 1

    -- Bind the socket to the address and port
    bind serverSocket $ addrAddress serverAddr

    -- Set the socket to listen mode
    listen serverSocket maxQueuedConnections

    return serverSocket

reply :: Socket -> HttpResponse -> IO ()
reply sock response = sendAll sock $ buildHttpResponse response

receiveRequest :: Socket -> IO BC.ByteString
receiveRequest clientSocket = recv clientSocket 4096

handleRequest :: HttpRequest -> HttpResponse
handleRequest request = case target request of
    "/" -> createResponse 200 "OK" ""
    _   -> createResponse 404 "Not Found" ""

handleConnection :: Socket -> IO ()
handleConnection clientSocket = do
    rawRequest <- receiveRequest(clientSocket)
    let response = case parseHttpRequest(rawRequest) of
            Right request -> handleRequest(request)
            Left _ -> createResponse 500 "Internal Server Error" "Malformed request"

    reply clientSocket response

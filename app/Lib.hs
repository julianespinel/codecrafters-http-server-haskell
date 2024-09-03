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

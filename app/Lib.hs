{-# LANGUAGE OverloadedStrings #-}

module Lib (bindServerSocket, handleConnection) where

import qualified Data.ByteString.Char8 as BC
import Data.List (isPrefixOf)
import Network.Socket
import Network.Socket.ByteString (recv, sendAll)
import Requests (HttpRequest (..), parseHttpRequest)
import Responses (HttpResponse (..), buildHttpResponse, createResponse)

-- Function to bind the server socket to the specified host and port
bindServerSocket :: String -> String -> Int -> IO Socket
bindServerSocket host port maxQueuedConnections = do
  addrInfo <- getAddrInfo (Just (defaultHints {addrFlags = [AI_PASSIVE]})) (Just host) (Just port)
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
  path
    | "/echo/" `isPrefixOf` path -> echoResponse request
    | otherwise -> createResponse 404 "Not Found" ""

-- Function to check if the target starts with "/echo/" and return the remainder
getEchoTarget :: HttpRequest -> Maybe String
getEchoTarget request =
  let prefix = "/echo/"
      targetPath = target request
   in if prefix `isPrefixOf` targetPath
        then Just (drop (length prefix) targetPath)
        else Nothing

echoResponse :: HttpRequest -> HttpResponse
echoResponse request =
  case getEchoTarget request of
    Just echoText -> createResponse 200 "OK" echoText
    Nothing -> createResponse 404 "Not Found" "No echo target found."

handleConnection :: Socket -> IO ()
handleConnection clientSocket = do
  rawRequest <- receiveRequest clientSocket
  let response = case parseHttpRequest rawRequest of
        Right request -> handleRequest request
        Left _ -> createResponse 500 "Internal Server Error" "Malformed request"

  reply clientSocket response

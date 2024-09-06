{-# LANGUAGE OverloadedStrings #-}

module Lib (bindServerSocket, handleConnection) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.List (isPrefixOf)
import qualified Data.Map as Map
import Network.Socket
import Network.Socket.ByteString (recv, sendAll)
import Requests (HttpRequest (..), parseHttpRequest)
import qualified Requests as Req
import Responses (HttpResponse (..), buildHttpResponse, createResponse)
import System.Directory (findFile)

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

handleRequest :: HttpRequest -> Maybe String -> IO HttpResponse
handleRequest request maybeDir = case target request of
  "/" -> return $ createResponse 200 "OK" ""
  path
    | "/echo/" `isPrefixOf` path -> return $ echoResponse request
    | "/user-agent" `isPrefixOf` path -> return $ userAgentResponse request
    | "/files/" `isPrefixOf` path -> fileResponse request maybeDir
    | otherwise -> return $ createResponse 404 "Not Found" ""

-- Function to check if the target starts with "/echo/" and return the remainder
getEchoTarget :: HttpRequest -> Maybe String
getEchoTarget request =
  let prefix = "/echo/"
      targetPath = target request
   in if prefix `isPrefixOf` targetPath
        then Just (drop (length prefix) targetPath)
        else Nothing

getUrlAfter :: HttpRequest -> String -> Maybe String
getUrlAfter request prefix =
  let targetPath = target request
   in if prefix `isPrefixOf` targetPath
        then Just (drop (length prefix) targetPath)
        else Nothing

getUserAgent :: HttpRequest -> Maybe String
getUserAgent request = Map.lookup "User-Agent" (Req.headers request)

echoResponse :: HttpRequest -> HttpResponse
echoResponse request =
  case getEchoTarget request of
    Just echoText -> createResponse 200 "OK" echoText
    Nothing -> createResponse 404 "Not Found" "No echo target found."

userAgentResponse :: HttpRequest -> HttpResponse
userAgentResponse request =
  case getUserAgent request of
    Just userAgent -> createResponse 200 "OK" userAgent
    Nothing -> createResponse 404 "Not Found" "No echo user-agent found."

fileResponse :: HttpRequest -> Maybe FilePath -> IO HttpResponse
fileResponse request maybeDir =
  case getUrlAfter request "/files/" of
    Nothing -> return $ createResponse 404 "Not Found" "No file name provided."
    Just fileName -> handleFile fileName maybeDir

handleFile :: FilePath -> Maybe FilePath -> IO HttpResponse
handleFile fileName maybeDir =
  case maybeDir of
    Nothing -> return $ createResponse 404 "Not Found" "No directory specified."
    Just dir -> do
      mFilePath <- findFile [dir] fileName
      case mFilePath of
        Nothing -> return $ createResponse 404 "Not Found" "File not found in specified directory."
        Just filePath -> fmap (createResponse 200 "OK" . BC.unpack) (BS.readFile filePath)

handleConnection :: Socket -> Maybe String -> IO ()
handleConnection clientSocket maybeDir = do
  rawRequest <- receiveRequest clientSocket
  response <- case parseHttpRequest rawRequest of
    Right request -> handleRequest request maybeDir
    Left _ -> return $ createResponse 500 "Internal Server Error" "Malformed request"

  reply clientSocket response

{-# LANGUAGE OverloadedStrings #-}

module Lib (bindServerSocket, handleConnection) where

import Control.Monad (guard)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Maybe (MaybeT (..), runMaybeT)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.List (isPrefixOf)
import qualified Data.Map as Map
import Network.Socket
import Network.Socket.ByteString (recv, sendAll)
import Requests (HttpRequest (..), parseHttpRequest)
import qualified Requests as Req
import Responses (HttpResponse (..), buildHttpResponse, createResponse, readFileResponse)
import System.Directory (doesDirectoryExist, findFile)
import System.FilePath ((</>))
import Preprocessor (preProcess)
import Postprocessor (postProcess)

-- Function to bind the server socket to the specified host and port
bindServerSocket :: String -> String -> Int -> IO Socket
bindServerSocket host port maxQueuedConnections = do
  addrInfo <- getAddrInfo (Just (defaultHints{addrFlags = [AI_PASSIVE]})) (Just host) (Just port)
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
handleRequest request maybeDir =
  case method request of
    "GET" -> case target request of
      "/" -> return $ createResponse 200 "OK" ""
      path
        | "/echo/" `isPrefixOf` path -> return $ echoResponse request
        | "/user-agent" `isPrefixOf` path -> return $ userAgentResponse request
        | "/files/" `isPrefixOf` path -> fileResponse request maybeDir
        | otherwise -> return $ createResponse 404 "Not Found" ""
    "POST" -> case target request of
      path
        | "/files/" `isPrefixOf` path -> createFileResponse request maybeDir
        | otherwise -> return $ createResponse 404 "Not Found" ""
    _ -> return $ createResponse 405 "Method Not Allowed" ""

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
  case getUrlAfter request "/echo/" of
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
        Just filePath -> readFileResponse 200 "OK" filePath

createFile :: Maybe FilePath -> String -> String -> IO (Either String FilePath)
createFile Nothing _ _ = return $ Left "Error: No directory specified."
createFile (Just dir) fileName fileContents = do
  result <- runMaybeT $ do
    lift $ guard =<< doesDirectoryExist dir
    let filePath = dir </> fileName
    lift $ BS.writeFile filePath (BC.pack fileContents)
    return filePath
  return $ case result of
    Just path -> Right path
    Nothing -> Left "Error: Directory does not exist."

createFileResponse :: HttpRequest -> Maybe FilePath -> IO HttpResponse
createFileResponse request maybeDir =
  case getUrlAfter request "/files/" of
    Nothing -> return $ createResponse 404 "Not Found" "No file name provided."
    Just fileName ->
      createFile maybeDir fileName (requestBody request)
        >>= either handleError handleSuccess
 where
  handleError errMsg = return $ createResponse 400 "Bad Request" errMsg
  handleSuccess _ = return $ createResponse 201 "Created" ""

handleConnection :: Socket -> Maybe String -> IO ()
handleConnection clientSocket maybeDir = do
  rawRequest <- receiveRequest clientSocket
  let httpRequest = parseHttpRequest rawRequest
  let request = preProcess httpRequest

  response <- case request of
    Left _ -> return $ createResponse 500 "Internal Server Error" "Malformed request"
    Right req -> handleRequest req maybeDir

  let finalResponse = postProcess request response
  reply clientSocket finalResponse

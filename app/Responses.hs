{-# LANGUAGE OverloadedStrings #-}

module Responses (HttpResponse (..), buildHttpResponse, createResponse) where

import qualified Data.ByteString.Char8 as BC
import qualified Data.Map as Map

-- Define the HttpResponse data type
data HttpResponse = HttpResponse
  { -- The HTTP protocol version (e.g., "HTTP/1.1")
    protocolVersion :: String,
    -- The status code (e.g., 200, 404)
    statusCode :: Int,
    -- The reason phrase (e.g., "OK", "Not Found")
    reasonPhrase :: String,
    -- Headers as a dictionary (key-value pairs)
    headers :: Map.Map String String,
    -- The body of the response (as a String)
    responseBody :: String
  }
  deriving (Show, Eq)

buildHttpResponse :: HttpResponse -> BC.ByteString
buildHttpResponse response =
  let statusLine = BC.pack $ protocolVersion response ++ " " ++ show (statusCode response) ++ " " ++ reasonPhrase response ++ "\r\n"
      headerLines = Map.foldrWithKey (\key value acc -> BC.pack (key ++ ": " ++ value ++ "\r\n") <> acc) "" (headers response)
      body = BC.pack $ responseBody response
   in statusLine <> headerLines <> "\r\n" <> body

-- Function to create a basic HTTP response
createResponse :: Int -> String -> String -> HttpResponse
createResponse statusCode reasonPhrase body =
  HttpResponse
    { protocolVersion = "HTTP/1.1",
      statusCode = statusCode,
      reasonPhrase = reasonPhrase,
      headers = Map.fromList [("Content-Type", "text/plain"), ("Content-Length", show (length body))],
      responseBody = body
    }

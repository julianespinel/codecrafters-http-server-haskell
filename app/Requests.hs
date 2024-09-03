{-# LANGUAGE OverloadedStrings #-}

module Requests (HttpRequest (..), parseHttpRequest) where

import qualified Data.ByteString.Char8 as BC
import Data.List (foldl')
import qualified Data.Map as Map

-- Define the HttpRequest data type
data HttpRequest = HttpRequest
  { -- The HTTP method (e.g., "GET", "POST")
    method :: String,
    -- The request target (e.g., "/index.html")
    target :: String,
    -- The HTTP protocol version (e.g., "HTTP/1.1")
    protocolVersion :: String,
    -- Headers as a dictionary (key-value pairs)
    headers :: Map.Map String String,
    -- The body of the request (as a String)
    requestBody :: String
  }
  deriving (Show, Eq)

-- Function to parse an HttpRequest from a ByteString
parseHttpRequest :: BC.ByteString -> Either String HttpRequest
parseHttpRequest rawRequest =
  case BC.lines rawRequest of
    -- Ensure the request is non-empty and has at least a start-line
    (startLine : rest) -> do
      let (mtd, tgt, ver) = parseStartLine startLine
          (hdrs, body) = parseHeadersAndBody rest
      return
        HttpRequest
          { method = mtd,
            target = tgt,
            protocolVersion = ver,
            headers = hdrs,
            requestBody = BC.unpack body
          }
    _ -> Left "Invalid HTTP request: Empty or malformed"

-- Helper function to parse the start-line of the request
parseStartLine :: BC.ByteString -> (String, String, String)
parseStartLine line =
  case BC.words line of
    [mtd, tgt, ver] -> (BC.unpack mtd, BC.unpack tgt, BC.unpack ver)
    _ -> error "Invalid HTTP request: Malformed start line"

-- Helper function to parse headers and body
parseHeadersAndBody :: [BC.ByteString] -> (Map.Map String String, BC.ByteString)
parseHeadersAndBody rawLines =
  let (headerLines, bodyLines) = break BC.null rawLines
      hdrs = foldl' parseHeaderLine Map.empty headerLines
      body = BC.unlines (drop 1 bodyLines) -- drop 1 to skip the blank line
   in (hdrs, body)

-- Helper function to parse an individual header line
parseHeaderLine :: Map.Map String String -> BC.ByteString -> Map.Map String String
parseHeaderLine headersMap line =
  case BC.break (== ':') line of
    (key, value) -> Map.insert (BC.unpack $ BC.strip key) (BC.unpack $ BC.strip $ BC.drop 1 value) headersMap

{-# LANGUAGE OverloadedStrings #-}

module Requests (HttpRequest (..), parseHttpRequest) where

import qualified Data.ByteString.Char8 as BC
import Data.List (foldl')
import qualified Data.Map as Map

data HttpRequest = HttpRequest
  { method :: String,
    target :: String,
    protocolVersion :: String,
    headers :: Map.Map String String,
    requestBody :: String
  }
  deriving (Show, Eq)

-- Function to parse an HttpRequest from a ByteString
parseHttpRequest :: BC.ByteString -> Either String HttpRequest
parseHttpRequest rawRequest =
  case splitByCRLF rawRequest of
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
            requestBody = BC.unpack $ BC.strip body
          }
    _ -> Left "Invalid HTTP request: Empty or malformed"

-- Function to split a ByteString by "\r\n"
splitByCRLF :: BC.ByteString -> [BC.ByteString]
splitByCRLF bs
  | BC.null bs = []
  | otherwise =
      let (first, rest) = BC.breakSubstring "\r\n" bs
       in first : case BC.stripPrefix "\r\n" rest of
            Just remaining -> splitByCRLF remaining
            Nothing -> [rest]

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
      body = cleanBody (drop 1 bodyLines) -- drop 1 to skip the blank line
   in (hdrs, body)

-- Helper function to parse an individual header line
parseHeaderLine :: Map.Map String String -> BC.ByteString -> Map.Map String String
parseHeaderLine headersMap line =
  case BC.break (== ':') line of
    (key, value) -> Map.insert (BC.unpack $ BC.strip key) (BC.unpack $ BC.strip $ BC.drop 1 value) headersMap

-- Helper function to clean the body by removing the last empty line if present
cleanBody :: [BC.ByteString] -> BC.ByteString
cleanBody bodyLines =
  case reverse bodyLines of
    (lastLine : rest) | BC.null lastLine -> BC.unlines (reverse rest) -- Remove last line if it's empty
    _ -> BC.unlines bodyLines -- Otherwise, just join the lines as-is

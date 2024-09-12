{-# LANGUAGE OverloadedStrings #-}

module Compressors (compress) where

import Requests (HttpRequest (..))
import qualified Requests as Req
import Responses (HttpResponse (..))
import qualified Responses as Res

import qualified Codec.Compression.GZip as GZip
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map as Map

compress :: Either String HttpRequest -> HttpResponse -> HttpResponse
compress (Left _) response = response
compress (Right request) response =
    case Map.lookup "Accept-Encoding" (Req.headers request) of
        Just encoding | "gzip" `BC.isInfixOf` BC.pack encoding -> gzipCompress response
        _ -> response

gzipCompress :: HttpResponse -> HttpResponse
gzipCompress response =
    response
        { Res.headers = Map.insert "Content-Encoding" "gzip" (Res.headers response)
        , responseBody = gzipCompressBody (responseBody response)
        }

gzipCompressBody :: String -> String
gzipCompressBody = BC.unpack . BL.toStrict . GZip.compress . BL.fromStrict . BC.pack

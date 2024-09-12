{-# LANGUAGE OverloadedStrings #-}

module Postprocessor (postProcess) where

import Compressors (compress)
import qualified Data.ByteString.Char8 as BC
import qualified Data.Map as Map
import Debug.Trace (trace)
import Requests (HttpRequest (..))
import Responses (HttpResponse (..))
import qualified Responses as Res

logResponse :: HttpResponse -> HttpResponse
logResponse response = trace ("Response: " ++ show response) response

fixContentLength :: HttpResponse -> HttpResponse
fixContentLength response =
    let bodyLength = BC.length . BC.pack $ responseBody response
     in response{Res.headers = Map.insert "Content-Length" (show bodyLength) (Res.headers response)}

postProcess :: Either String HttpRequest -> HttpResponse -> HttpResponse
postProcess request = logResponse . fixContentLength . compress request

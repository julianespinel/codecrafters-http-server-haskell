{-# LANGUAGE OverloadedStrings #-}

module Postprocessor (postProcess) where

import Compressors (compress)
import Debug.Trace (trace)
import Requests (HttpRequest (..))
import Responses (HttpResponse (..))

logResponse :: HttpResponse -> HttpResponse
logResponse response = trace ("Response: " ++ show response) response

postProcess :: Either String HttpRequest -> HttpResponse -> HttpResponse
postProcess request = logResponse . compress request

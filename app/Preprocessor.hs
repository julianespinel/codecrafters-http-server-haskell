{-# LANGUAGE OverloadedStrings #-}

module Preprocessor (preProcess) where

import Debug.Trace (trace)
import Requests (HttpRequest (..))

preLog :: Either String HttpRequest -> Either String HttpRequest
preLog request =
    case request of
        Left err -> trace err Left err
        Right req -> trace ("Request: " ++ show req) Right req

preProcess :: Either String HttpRequest -> Either String HttpRequest
preProcess = preLog

# GHCI tests

To perform tests using GHCI, please do the following:

1. `cd app`
1. `ghci`

Then:

```haskell
:l Requests

import qualified Data.ByteString.Char8 as BC
testInput :: [BC.ByteString]
testInput = map BC.pack [ "Host: localhost:4221", "User-Agent: curl/7.81.0", "Accept: */*", "Content-Type: application/octet-stream", "Content-Length: 5", "", "12345"]

rawRequest = BC.pack "POST /files/number HTTP/1.1\r\nHost: localhost:4221\r\nUser-Agent: curl/7.64.1\r\nAccept: */*\r\nContent-Type: application/octet-stream\r\nContent-Length: 5\r\n\r\n12345"
parseHttpRequest rawRequest

parts = splitByCRLF rawRequest
rawLines = tail parts
```

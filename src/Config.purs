module Config where

-- | Whether to use a local server which lets in anyone with any name.
testBuild :: Boolean
testBuild = false

serverUrl :: String
serverUrl = if testBuild then "ws://127.0.0.1:8080" else "wss://kropki.org/ws"

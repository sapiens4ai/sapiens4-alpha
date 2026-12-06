module LambdaConfig where

import Assets (manifestRoute, shellRoute, workerRoute)
import Data.Text (Text)
import Network.HTTP.Types (HeaderName)

taskRootVariable :: String
taskRootVariable = "LAMBDA_TASK_ROOT"

runtimeApiVariable :: String
runtimeApiVariable = "AWS_LAMBDA_RUNTIME_API"

runtimeScheme :: String
runtimeScheme = "http://"

invocationPath :: String
invocationPath = "/2018-06-01/runtime/invocation/"

nextInvocation :: String
nextInvocation = "next"

responseSuffix :: String
responseSuffix = "/response"

postPrefix :: String
postPrefix = "POST "

missingRequestId :: String
missingRequestId = "Missing Lambda-Runtime-Aws-Request-Id"

requestIdHeader :: HeaderName
requestIdHeader = "Lambda-Runtime-Aws-Request-Id"

platformKey :: Text
platformKey = "platform"

secureWeb :: Text
secureWeb = "https://"

secureSocket :: Text
secureSocket = "wss://"

plainMime :: Text
plainMime = "text/plain"

contentTypeHeader :: Text
contentTypeHeader = "content-type"

policyHeader :: Text
policyHeader = "content-security-policy"

policySeparator :: Text
policySeparator = "; "

connectDirective :: Text
connectDirective = "connect-src 'self'"

fixedDirectives :: [Text]
fixedDirectives =
 [ "default-src 'none'", "script-src 'self'", "style-src 'self' 'unsafe-inline'", "img-src 'self' data:"
 , "font-src 'self'", "worker-src 'self'", "manifest-src 'self'", "base-uri 'none'", "form-action 'self'"
 , "frame-ancestors 'none'", "object-src 'none'" ]

fixedHeaders :: [(Text, Text)]
fixedHeaders =
 [ ("x-content-type-options", "nosniff")
 , ("referrer-policy", "no-referrer")
 , ("strict-transport-security", "max-age=31536000")
 , ("permissions-policy", "camera=(self), microphone=(self)")
 , ("cache-control", "no-cache") ]

phoneRoutes :: [Text]
phoneRoutes =
 [ shellRoute, "/workspace/app.js", "/theme.js", "/remote-vendor.js", "/remote-crypto.js", "/voice-worklet.js"
 , workerRoute, manifestRoute, "/corpora.css", "/remote-install.css", "/live.css", "/workspace/styles.css"
 , "/assets/sapi-theme.css", "/app-icon-180.png", "/app-icon-192.png", "/app-icon-512.png", "/favicon.svg"
 , "/favicon-dark.svg", "/ai-codex.svg", "/ai-claude.svg", "/ai-gemini.svg", "/ai-kimi.svg" ]

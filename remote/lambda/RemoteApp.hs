-- RemoteApp._.hs blueprint from step 1 RemoteApp.spec and step 2 RemoteApp.contract
-- step 5 copies exports order and section comments one-to-one into remote/lambda/RemoteApp.hs · Main.hs keeps only main = run
-- no FFI: lambda runtime api through http-client · json through aeson · sha256 through cryptohash-sha256
-- Network.HTTP.Client and wai stay qualified so the method headers and body fields never clash
-- shared code is reused not redeclared: Assets for EntryRoute ShellPage WorkerStamp InstallManifest · Endpoints for relays
-- SignedCodeOnly is a deploy obligation and RelayServesNoCode a relay obligation · neither is lambda code

module RemoteApp
  ( Origin, AppOrigin, appOriginText, UrlPath, MimeType, HeaderName, HeaderValue, Body, Relay
  , Method (..), RawEvent (..), PhoneRequest (..), Reply (..), Site (..)
  , RemoteAppConstants (..), remoteAppConstants
  , readEvent, requestRoute, phoneFile, renderFile, methodReply, failureReply, relaysForOrigin
  , socketOrigin, contentPolicy, replyHeaders, answer, wireReply, digest
  , RequestId (..), Invocation (..), RuntimeNames (..), runtimeNames, RemoteAppIO (..), runtimeIO, run
  ) where

import Assets
  ( Asset (..), AssetRewrite (..), InstallTarget, assetBytes, assetRewrite, installManifest, installTarget, lookupAsset
  , manifestRoute, remoteEntry, remoteHtml, remoteRoute, shellRoute, stampWorker, textBody, workerRoute )
import qualified Endpoints as E
import Control.Monad (join, void)
import qualified Crypto.Hash.SHA256 as SHA256
import Data.Aeson (FromJSON, ToJSON, decode, encode)
import qualified Data.Aeson.Key as Key
import Data.Aeson.KeyMap (KeyMap)
import qualified Data.Aeson.KeyMap as KeyMap
import Data.ByteString (ByteString)
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy as Lazy
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import GHC.Generics (Generic)
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Types (Status, StdMethod (GET, HEAD), methodPost, status200, status400, status404, status405, status500)
import qualified Network.HTTP.Types as Types
import qualified Network.HTTP.Types.Header as Header
import System.Environment (getEnv)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- pure code.

type Origin = Text

-- <!security-check>no request field can change which relays the page trusts
-- OneOrigin: the only value lives in remoteAppConstants · constructor hidden
newtype AppOrigin = AppOrigin Origin deriving (Eq, Show)

type UrlPath = Text

type MimeType = Text

type HeaderName = Text

type HeaderValue = Text

type Body = Lazy.ByteString

-- endpoints.json relay with origin and optional app
type Relay = E.BuiltinRelay

data Method = Get | Head | OtherMethod deriving (Eq, Show)

-- function url payload 2.0 bytes before validation
newtype RawEvent = RawEvent Lazy.ByteString deriving (Eq, Show)

-- payload 2.0 shapes · aeson Generic reads and writes them by field name so no key strings exist · not exported
data UrlHttp = UrlHttp { method :: Text } deriving Generic

data UrlContext = UrlContext { http :: UrlHttp } deriving Generic

-- <!security-check>the event type has no domainName so no request field can change the trusted relays
data UrlEvent = UrlEvent { rawPath :: Text, rawQueryString :: Maybe Text, requestContext :: UrlContext } deriving Generic

-- headers carry replyHeaders · body is base64
data UrlReply = UrlReply { statusCode :: Int, headers :: KeyMap Text, body :: Text, isBase64Encoded :: Bool } deriving Generic

instance FromJSON UrlHttp

instance FromJSON UrlContext

instance FromJSON UrlEvent

instance ToJSON UrlReply

-- built from method rawPath and the platform query only · never from requestContext.domainName
data PhoneRequest = PhoneRequest
  { requestMethod :: Method, requestPath :: UrlPath, requestPlatform :: Maybe InstallTarget }

-- headers are added by wireReply so every reply carries them
data Reply = Reply { replyStatus :: Status, replyMime :: MimeType, replyBody :: Body }

-- loaded once per container · siteRelays already filtered by relaysForOrigin
data Site = Site { siteRelays :: [Origin], siteFiles :: Map UrlPath (Asset, Body) }

-- constants pinned by steps 1 and 2 · shellRoute betaRoute install slugs worker prefix and length and htmlMime stay in Assets
data RemoteAppConstants = RemoteAppConstants
  { appOrigin :: AppOrigin, secureWeb, secureSocket, connectDirective, policySeparator, platformQuery :: Text
  , phoneRoutes :: [UrlPath], contentTypeHeader, policyHeader :: HeaderName, fixedDirectives :: [Text]
  , fixedHeaders :: [(HeaderName, HeaderValue)], plainMime :: MimeType
  , okStatus, unreadableStatus, missingStatus, methodStatus, brokenStatus :: Status }

-- https://5x5sqacptisruh6usxnuivjykq0ycsyo.lambda-url.eu-north-1.on.aws https:// wss:// connect-src 'self' "; " platform · the 22 phone routes
-- content-type content-security-policy · the 11 fixed directives · the 5 fixed headers · text/plain · 200 400 404 405 500
remoteAppConstants :: RemoteAppConstants
remoteAppConstants = RemoteAppConstants
  { appOrigin = AppOrigin "https://5x5sqacptisruh6usxnuivjykq0ycsyo.lambda-url.eu-north-1.on.aws"
  , secureWeb = "https://", secureSocket = "wss://", connectDirective = "connect-src 'self'", policySeparator = "; "
  , platformQuery = "platform"
  , phoneRoutes =
      [ shellRoute, "/workspace/app.js", "/theme.js", "/remote-vendor.js", "/remote-crypto.js", "/voice-worklet.js"
      , workerRoute, manifestRoute, "/corpora.css", "/remote-install.css", "/live.css", "/workspace/styles.css"
      , "/assets/sapi-theme.css", "/app-icon-180.png", "/app-icon-192.png", "/app-icon-512.png", "/favicon.svg"
      , "/favicon-dark.svg", "/ai-codex.svg", "/ai-claude.svg", "/ai-gemini.svg", "/ai-kimi.svg" ]
  , contentTypeHeader = "content-type", policyHeader = "content-security-policy"
  , fixedDirectives =
      [ "default-src 'none'", "script-src 'self'", "style-src 'self' 'unsafe-inline'", "img-src 'self' data:"
      , "font-src 'self'", "worker-src 'self'", "manifest-src 'self'", "base-uri 'none'", "form-action 'self'"
      , "frame-ancestors 'none'", "object-src 'none'" ]
  , fixedHeaders =
      [ ("x-content-type-options", "nosniff"), ("referrer-policy", "no-referrer")
      , ("strict-transport-security", "max-age=31536000"), ("permissions-policy", "camera=(self), microphone=(self)")
      , ("cache-control", "no-cache") ]
  , plainMime = "text/plain"
  , okStatus = status200, unreadableStatus = status400, missingStatus = status404, methodStatus = status405
  , brokenStatus = status500 }

appOriginText :: AppOrigin -> Origin
appOriginText (AppOrigin origin) = origin

-- UnreadableEvent: Nothing when the event cannot be read · an unknown platform query gives requestPlatform Nothing
readEvent :: RawEvent -> Maybe PhoneRequest
readEvent (RawEvent raw) = fmap phoneRequest (decode raw)

-- EntryRoute: Assets remoteEntry then remoteRoute · install and beta entries open the shell
requestRoute :: PhoneRequest -> UrlPath
requestRoute request = remoteRoute (remoteEntry (requestPath request))

-- <!security-check>host only files such as the host crypto page never leave through the app origin
-- PhoneRoutesOnly: Nothing for any route outside phoneRoutes answers 404
phoneFile :: Site -> UrlPath -> Maybe (Asset, Body)
phoneFile site route =
  let allowed = route `elem` phoneRoutes remoteAppConstants
      found = Map.lookup route (siteFiles site)
   in if allowed then found else Nothing

-- ShellPage through Assets remoteHtml with siteRelays · WorkerStamp through Assets stampWorker over every site file
-- InstallManifest through Assets installManifest · a known platform sets start_url · none keeps it · broken answers 500
renderFile :: Site -> PhoneRequest -> (Asset, Body) -> Reply
renderFile site request (entry, content) =
  let found = Reply (okStatus remoteAppConstants) (assetMime entry)
      shell = textBody (remoteHtml (siteRelays site) (remoteEntry (requestPath request))) content
      worker = textBody (stampWorker digest (servedContents site)) content
      manifest = installManifest (requestPlatform request) content
      broken = failureReply (brokenStatus remoteAppConstants)
   in case assetRewrite entry of
        ShellPage -> found shell
        WorkerScript -> found worker
        InstallManifest -> either (const broken) found manifest
        PlainAsset -> found content

-- ReadOnlyMethods: Get keeps the reply · Head empties the body · OtherMethod answers 405
methodReply :: Method -> Reply -> Reply
methodReply requested reply = case requested of
  Get -> reply
  Head -> reply { replyBody = Lazy.empty }
  OtherMethod -> failureReply (methodStatus remoteAppConstants)

-- status code with its reason as text/plain
failureReply :: Status -> Reply
failureReply status = Reply status (plainMime remoteAppConstants) (Lazy.fromStrict (Types.statusMessage status))

-- RelaysForOrigin: origins whose app is appOrigin in endpoints order
relaysForOrigin :: [Relay] -> [Origin]
relaysForOrigin relays =
  let origin = appOriginText (appOrigin remoteAppConstants)
   in [E.builtinOrigin relay | relay <- relays, E.builtinApp relay == Just origin]

-- https origin to its wss origin · anything else unchanged
socketOrigin :: Origin -> Origin
socketOrigin origin =
  let socketOf rest = secureSocket remoteAppConstants <> rest
   in maybe origin socketOf (Text.stripPrefix (secureWeb remoteAppConstants) origin)

-- fixedDirectives then connectDirective with each relay and its socket origin
contentPolicy :: [Origin] -> HeaderValue
contentPolicy relays =
  let sources = concatMap (\origin -> [origin, socketOrigin origin]) relays
      connect = Text.unwords (connectDirective remoteAppConstants : sources)
   in Text.intercalate (policySeparator remoteAppConstants) (fixedDirectives remoteAppConstants <> [connect])

-- <!security-check>the page may load code only from its own origin and connect only to its own relays
-- ReplyHeaders: content type then contentPolicy then fixedHeaders
replyHeaders :: [Origin] -> Reply -> [(HeaderName, HeaderValue)]
replyHeaders relays reply =
  let typed = (contentTypeHeader remoteAppConstants, replyMime reply)
      policy = (policyHeader remoteAppConstants, contentPolicy relays)
   in typed : policy : fixedHeaders remoteAppConstants

-- the relays named and the reply · an unreadable event answers 400 and names no relay so connect-src is 'self' only
answer :: Site -> RawEvent -> ([Origin], Reply)
answer site event =
  let unreadable = ([], failureReply (unreadableStatus remoteAppConstants))
   in maybe unreadable (answerRequest site) (readEvent event)

-- the UrlReply with replyHeaders and a base64 body
wireReply :: [Origin] -> Reply -> UrlReply
wireReply relays reply =
  let headerPairs = [(Key.fromText name, value) | (name, value) <- replyHeaders relays reply]
      encodedBody = TextEncoding.decodeUtf8 (Base64.encode (Lazy.toStrict (replyBody reply)))
   in UrlReply
        { statusCode = Types.statusCode (replyStatus reply), headers = KeyMap.fromList headerPairs
        , body = encodedBody, isBase64Encoded = True }

-- lowercase hex sha256 for stampWorker
digest :: ByteString -> Text
digest bytes = TextEncoding.decodeUtf8 (Lazy.toStrict (Builder.toLazyByteString (Builder.byteStringHex (SHA256.hash bytes))))

phoneRequest :: UrlEvent -> PhoneRequest
phoneRequest event =
  let methodName = method (http (requestContext event))
      platform = rawQueryString event >>= platformOf
   in PhoneRequest (methodOf methodName) (rawPath event) platform

platformOf :: Text -> Maybe InstallTarget
platformOf query =
  let parameters = Types.parseQueryText (TextEncoding.encodeUtf8 query)
      slug = join (lookup (platformQuery remoteAppConstants) parameters)
   in slug >>= installTarget

methodOf :: Text -> Method
methodOf name =
  let parsed = Types.parseMethod (TextEncoding.encodeUtf8 name)
      known standard = fromMaybe OtherMethod (lookup standard knownMethods)
   in either (const OtherMethod) known parsed

knownMethods :: [(StdMethod, Method)]
knownMethods = [(GET, Get), (HEAD, Head)]

answerRequest :: Site -> PhoneRequest -> ([Origin], Reply)
answerRequest site request =
  let missing = failureReply (missingStatus remoteAppConstants)
      served = maybe missing (renderFile site request) (phoneFile site (requestRoute request))
   in (siteRelays site, methodReply (requestMethod request) served)

servedContents :: Site -> [Body]
servedContents site =
  let contentOf route = fmap snd (Map.lookup route (siteFiles site))
   in mapMaybe contentOf (phoneRoutes remoteAppConstants)

-- io.

newtype RequestId = RequestId ByteString deriving (Eq, Show)

data Invocation = Invocation RequestId RawEvent

-- aws lambda runtime api wire names · only runtimeIO and run read them
data RuntimeNames = RuntimeNames
  { taskRootVariable, runtimeApiVariable, runtimeScheme, invocationPath, nextPath, responseSuffix :: String
  , requestIdHeader :: Header.HeaderName, missingRequestIdLine :: String }

-- LAMBDA_TASK_ROOT AWS_LAMBDA_RUNTIME_API http:// /2018-06-01/runtime/invocation/ next /response Lambda-Runtime-Aws-Request-Id
runtimeNames :: RuntimeNames
runtimeNames = RuntimeNames
  { taskRootVariable = "LAMBDA_TASK_ROOT", runtimeApiVariable = "AWS_LAMBDA_RUNTIME_API", runtimeScheme = "http://"
  , invocationPath = "/2018-06-01/runtime/invocation/", nextPath = "next", responseSuffix = "/response"
  , requestIdHeader = "Lambda-Runtime-Aws-Request-Id", missingRequestIdLine = "Missing Lambda-Runtime-Aws-Request-Id" }

data RemoteAppIO = RemoteAppIO
  { -- reads the signed files under the task root for these routes only
    readSiteFiles :: [UrlPath] -> IO (Map UrlPath (Asset, Body))
  , readEndpointsRelays :: IO [Relay]
    -- waits for the next event · Nothing when the runtime sends no request id so no reply can be posted
  , nextInvocation :: IO (Maybe Invocation)
  , postReply :: RequestId -> UrlReply -> IO ()
  }

-- task root and runtime api from runtimeNames variables
runtimeIO :: FilePath -> String -> IO RemoteAppIO
runtimeIO root api = do
  manager <- HTTP.newManager HTTP.defaultManagerSettings { HTTP.managerResponseTimeout = HTTP.responseTimeoutNone }
  let base = runtimeScheme runtimeNames <> api <> invocationPath runtimeNames
  next <- HTTP.parseRequest (base <> nextPath runtimeNames)
  let readSite routes = do
        let entries = mapMaybe lookupAsset routes
        files <- traverse (\entry -> fmap (\content -> (assetRoute entry, (entry, content))) (assetBytes root entry)) entries
        pure (Map.fromList files)
      readRelays = do
        endpoints <- E.readEndpointsAt root
        pure (E.builtinRelays endpoints)
      nextEvent = do
        response <- HTTP.httpLbs next manager
        let requestId = lookup (requestIdHeader runtimeNames) (HTTP.responseHeaders response)
            event = RawEvent (HTTP.responseBody response)
        pure (fmap (\found -> Invocation (RequestId found) event) requestId)
      post (RequestId requestId) reply = do
        target <- HTTP.parseRequest (base <> Char8.unpack requestId <> responseSuffix runtimeNames)
        let request = target { HTTP.method = methodPost, HTTP.requestBody = HTTP.RequestBodyLBS (encode reply) }
        void (HTTP.httpLbs request manager)
  pure RemoteAppIO { readSiteFiles = readSite, readEndpointsRelays = readRelays, nextInvocation = nextEvent, postReply = post }

-- loads Site once then answers invocations · stops on Nothing so the runtime starts a fresh process
run :: IO ()
run = do
  root <- getEnv (taskRootVariable runtimeNames)
  api <- getEnv (runtimeApiVariable runtimeNames)
  io <- runtimeIO root api
  files <- readSiteFiles io (phoneRoutes remoteAppConstants)
  relays <- readEndpointsRelays io
  let site = Site { siteRelays = relaysForOrigin relays, siteFiles = files }
      stop = do
        hPutStrLn stderr (missingRequestIdLine runtimeNames)
        exitFailure
      replyTo (Invocation requestId event) = do
        let (named, reply) = answer site event
        postReply io requestId (wireReply named reply)
        serveNext
      serveNext = do
        invocation <- nextInvocation io
        maybe stop replyTo invocation
  serveNext

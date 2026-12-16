module RemoteApp
  ( Origin (..), AppOrigin, appOriginText, UrlPath (..), MimeType (..), HeaderName (..), HeaderValue (..), Body, Relay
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
import Data.Aeson (FromJSON, ToJSON, eitherDecode, encode)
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
import Network.HTTP.Types (Status)
import qualified Network.HTTP.Types as Types
import qualified Network.HTTP.Types.Header as Header
import System.Environment (getEnv)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

newtype Origin = Origin Text deriving (Eq, Show)

newtype AppOrigin = AppOrigin Origin deriving (Eq, Show)

newtype UrlPath = UrlPath Text deriving (Eq, Ord, Show)

newtype MimeType = MimeType Text deriving (Eq, Show)

newtype HeaderName = HeaderName Text deriving (Eq, Show)

newtype HeaderValue = HeaderValue Text deriving (Eq, Show)

type Body = Lazy.ByteString

type Relay = E.BuiltinRelay

data Method = Get | Head | OtherMethod deriving (Eq, Show)

newtype RawEvent = RawEvent Lazy.ByteString deriving (Eq, Show)

data UrlHttp = UrlHttp { method :: Text } deriving Generic

data UrlContext = UrlContext { http :: UrlHttp } deriving Generic

data UrlEvent = UrlEvent { rawPath :: Text, rawQueryString :: Maybe Text, requestContext :: UrlContext } deriving Generic

data UrlReply = UrlReply { statusCode :: Int, headers :: KeyMap Text, body :: Text, isBase64Encoded :: Bool } deriving Generic

instance FromJSON UrlHttp

instance FromJSON UrlContext

instance FromJSON UrlEvent

instance ToJSON UrlReply

data PhoneRequest = PhoneRequest
  { requestMethod :: Method, requestPath :: UrlPath, requestPlatform :: Maybe InstallTarget }

data Reply = Reply { replyStatus :: Status, replyMime :: MimeType, replyBody :: Body }

data Site = Site { siteRelays :: [Origin], siteFiles :: Map UrlPath (Asset, Body) }

data RemoteAppConstants = RemoteAppConstants
  { appOrigin :: AppOrigin, secureWeb, secureSocket, connectDirective, policySeparator, platformQuery :: Text
  , phoneRoutes :: [UrlPath], contentTypeHeader, policyHeader :: HeaderName, fixedDirectives :: [Text]
  , fixedHeaders :: [(HeaderName, HeaderValue)], plainMime :: MimeType
  , okStatus, unreadableStatus, missingStatus, methodStatus, brokenStatus :: Status }

remoteAppConstants :: RemoteAppConstants
remoteAppConstants = RemoteAppConstants
  { appOrigin = AppOrigin (Origin "https://5x5sqacptisruh6usxnuivjykq0ycsyo.lambda-url.eu-north-1.on.aws")
  , secureWeb = "https://", secureSocket = "wss://", connectDirective = "connect-src 'self'", policySeparator = "; "
  , platformQuery = "platform"
  , phoneRoutes = map UrlPath
      [ shellRoute, "/workspace/app.js", "/theme.js", "/remote-vendor.js", "/remote-crypto.js", "/voice-worklet.js"
      , workerRoute, manifestRoute, "/corpora.css", "/remote-install.css", "/live.css", "/workspace/styles.css"
      , "/assets/sapi-theme.css", "/app-icon-180.png", "/app-icon-192.png", "/app-icon-512.png", "/favicon.svg"
      , "/favicon-dark.svg", "/ai-codex.svg", "/ai-claude.svg", "/ai-gemini.svg", "/ai-kimi.svg" ]
  , contentTypeHeader = HeaderName "content-type", policyHeader = HeaderName "content-security-policy"
  , fixedDirectives =
      [ "default-src 'none'", "script-src 'self'", "style-src 'self' 'unsafe-inline'", "img-src 'self' data:"
      , "font-src 'self'", "worker-src 'self'", "manifest-src 'self'", "base-uri 'none'", "form-action 'self'"
      , "frame-ancestors 'none'", "object-src 'none'" ]
  , fixedHeaders =
      [ (HeaderName name, HeaderValue value)
      | (name, value) <-
          [ ("x-content-type-options", "nosniff"), ("referrer-policy", "no-referrer")
          , ("strict-transport-security", "max-age=31536000"), ("permissions-policy", "camera=(self), microphone=(self)")
          , ("cache-control", "no-cache") ] ]
  , plainMime = MimeType "text/plain"
  , okStatus = Types.status200, unreadableStatus = Types.status400, missingStatus = Types.status404
  , methodStatus = Types.status405, brokenStatus = Types.status500 }

appOriginText :: AppOrigin -> Origin
appOriginText (AppOrigin origin) = origin

readEvent :: RawEvent -> Maybe PhoneRequest
readEvent (RawEvent raw) = either (const Nothing) (\event -> Just (phoneRequest event)) (eitherDecode raw)

requestRoute :: PhoneRequest -> UrlPath
requestRoute request = UrlPath (remoteRoute (remoteEntry (urlPathText (requestPath request))))

phoneFile :: Site -> UrlPath -> Maybe (Asset, Body)
phoneFile site route =
  let allowed = route `elem` phoneRoutes remoteAppConstants
      found = Map.lookup route (siteFiles site)
   in if allowed then found else Nothing

renderFile :: Site -> PhoneRequest -> (Asset, Body) -> Reply
renderFile site request (entry, content) =
  let found = Reply (okStatus remoteAppConstants) (MimeType (assetMime entry))
      relayTexts = map originText (siteRelays site)
      shell = textBody (remoteHtml relayTexts (remoteEntry (urlPathText (requestPath request)))) content
      worker = textBody (stampWorker digest (servedContents site)) content
      manifest = installManifest (requestPlatform request) content
      broken = failureReply (brokenStatus remoteAppConstants)
   in case assetRewrite entry of
        ShellPage -> found shell
        WorkerScript -> found worker
        InstallManifest -> either (const broken) found manifest
        PlainAsset -> found content

methodReply :: Method -> Reply -> Reply
methodReply requested reply = case requested of
  Get -> reply
  Head -> reply { replyBody = Lazy.empty }
  OtherMethod -> failureReply (methodStatus remoteAppConstants)

failureReply :: Status -> Reply
failureReply status = Reply status (plainMime remoteAppConstants) (Lazy.fromStrict (Types.statusMessage status))

relaysForOrigin :: [Relay] -> [Origin]
relaysForOrigin relays =
  let appText = originText (appOriginText (appOrigin remoteAppConstants))
   in [Origin (E.builtinOrigin relay) | relay <- relays, E.builtinApp relay == Just appText]

socketOrigin :: Origin -> Origin
socketOrigin (Origin origin) =
  let socketOf rest = secureSocket remoteAppConstants <> rest
   in Origin (maybe origin socketOf (Text.stripPrefix (secureWeb remoteAppConstants) origin))

contentPolicy :: [Origin] -> HeaderValue
contentPolicy relays =
  let sources = concatMap (\origin -> [originText origin, originText (socketOrigin origin)]) relays
      connect = Text.unwords (connectDirective remoteAppConstants : sources)
   in HeaderValue (Text.intercalate (policySeparator remoteAppConstants) (fixedDirectives remoteAppConstants <> [connect]))

replyHeaders :: [Origin] -> Reply -> [(HeaderName, HeaderValue)]
replyHeaders relays reply =
  let MimeType mime = replyMime reply
      typed = (contentTypeHeader remoteAppConstants, HeaderValue mime)
      policy = (policyHeader remoteAppConstants, contentPolicy relays)
   in typed : policy : fixedHeaders remoteAppConstants

answer :: Site -> RawEvent -> ([Origin], Reply)
answer site event =
  let unreadable = ([], failureReply (unreadableStatus remoteAppConstants))
   in maybe unreadable (answerRequest site) (readEvent event)

wireReply :: [Origin] -> Reply -> UrlReply
wireReply relays reply =
  let headerPairs = [(Key.fromText name, value) | (HeaderName name, HeaderValue value) <- replyHeaders relays reply]
      encodedBody = TextEncoding.decodeUtf8 (Base64.encode (Lazy.toStrict (replyBody reply)))
   in UrlReply
        { statusCode = Types.statusCode (replyStatus reply), headers = KeyMap.fromList headerPairs
        , body = encodedBody, isBase64Encoded = True }

digest :: ByteString -> Text
digest bytes = TextEncoding.decodeUtf8 (Lazy.toStrict (Builder.toLazyByteString (Builder.byteStringHex (SHA256.hash bytes))))

originText :: Origin -> Text
originText (Origin origin) = origin

urlPathText :: UrlPath -> Text
urlPathText (UrlPath path) = path

phoneRequest :: UrlEvent -> PhoneRequest
phoneRequest event =
  let methodName = method (http (requestContext event))
      platform = rawQueryString event >>= platformOf
   in PhoneRequest (methodOf methodName) (UrlPath (rawPath event)) platform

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

knownMethods :: [(Types.StdMethod, Method)]
knownMethods = [(Types.GET, Get), (Types.HEAD, Head)]

answerRequest :: Site -> PhoneRequest -> ([Origin], Reply)
answerRequest site request =
  let missing = failureReply (missingStatus remoteAppConstants)
      served = maybe missing (renderFile site request) (phoneFile site (requestRoute request))
   in (siteRelays site, methodReply (requestMethod request) served)

servedContents :: Site -> [Body]
servedContents site =
  let contentOf route = fmap snd (Map.lookup route (siteFiles site))
   in mapMaybe contentOf (phoneRoutes remoteAppConstants)

newtype RequestId = RequestId ByteString deriving (Eq, Show)

data Invocation = Invocation RequestId RawEvent

data RuntimeNames = RuntimeNames
  { taskRootVariable, runtimeApiVariable, runtimeScheme, invocationPath, nextPath, responseSuffix :: String
  , requestIdHeader :: Header.HeaderName, missingRequestIdLine :: String }

runtimeNames :: RuntimeNames
runtimeNames = RuntimeNames
  { taskRootVariable = "LAMBDA_TASK_ROOT", runtimeApiVariable = "AWS_LAMBDA_RUNTIME_API", runtimeScheme = "http://"
  , invocationPath = "/2018-06-01/runtime/invocation/", nextPath = "next", responseSuffix = "/response"
  , requestIdHeader = "Lambda-Runtime-Aws-Request-Id", missingRequestIdLine = "Missing Lambda-Runtime-Aws-Request-Id" }

data RemoteAppIO = RemoteAppIO
  { readSiteFiles :: [UrlPath] -> IO (Map UrlPath (Asset, Body))
  , readEndpointsRelays :: IO [Relay]
  , nextInvocation :: IO (Maybe Invocation)
  , postReply :: RequestId -> UrlReply -> IO ()
  }

runtimeIO :: FilePath -> String -> IO RemoteAppIO
runtimeIO root api = do
  manager <- HTTP.newManager HTTP.defaultManagerSettings { HTTP.managerResponseTimeout = HTTP.responseTimeoutNone }
  let base = runtimeScheme runtimeNames <> api <> invocationPath runtimeNames
  next <- HTTP.parseRequest (base <> nextPath runtimeNames)
  let readSite routes = do
        let entries = mapMaybe (\route -> lookupAsset (urlPathText route)) routes
        files <- traverse (\entry -> fmap (\content -> (UrlPath (assetRoute entry), (entry, content))) (assetBytes root entry)) entries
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
        let request = target { HTTP.method = Types.methodPost, HTTP.requestBody = HTTP.RequestBodyLBS (encode reply) }
        void (HTTP.httpLbs request manager)
  pure RemoteAppIO { readSiteFiles = readSite, readEndpointsRelays = readRelays, nextInvocation = nextEvent, postReply = post }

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

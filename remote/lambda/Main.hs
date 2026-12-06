module Main (main) where

import Assets
import qualified Endpoints as E
import LambdaConfig
import Control.Monad (forever, join, void)
import qualified Crypto.Hash.SHA256 as SHA
import Data.Aeson
import qualified Data.Aeson.Key as K
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Client
import Network.HTTP.Types (StdMethod(GET, HEAD), Status, parseMethod, parseQueryText, statusCode, statusMessage,
 status200, status400, status404, status405, status500)
import System.Environment (getEnv)

newtype AppOrigin = AppOrigin Text

data Event = Event
 { eventMethod :: Either B.ByteString StdMethod
 , eventEntry :: RemoteEntry
 , eventOrigin :: AppOrigin
 , eventPlatform :: Maybe InstallTarget }

data Reply = Reply { replyStatus :: Status, replyMime :: Text, replyBody :: BL.ByteString }

data Site = Site { siteRelays :: [E.BuiltinRelay], siteFiles :: [(Asset, BL.ByteString)] }

instance FromJSON Event where
 parseJSON = withObject "Event" $ \o -> do
  context <- o .: "requestContext"
  http <- context .: "http"
  method <- http .: "method"
  path <- o .: "rawPath"
  domain <- context .: "domainName"
  query <- o .:? "rawQueryString"
  let platformParameter = lookup platformKey . parseQueryText . TE.encodeUtf8 =<< query
      platform = installTarget =<< join platformParameter
  pure (Event (parseMethod (TE.encodeUtf8 method)) (remoteEntry path) (AppOrigin (secureWeb <> domain)) platform)

main :: IO ()
main = do
 root <- getEnv taskRootVariable
 api <- getEnv runtimeApiVariable
 endpoints <- E.readEndpointsAt root
 files <- traverse (\entry -> (entry,) <$> assetBytes root entry) (mapMaybe lookupAsset phoneRoutes)
 manager <- newManager defaultManagerSettings { managerResponseTimeout = responseTimeoutNone }
 let site = Site (E.builtinRelays endpoints) files
     base = runtimeScheme <> api <> invocationPath
 next <- parseRequest (base <> nextInvocation)
 forever $ do
  invocation <- httpLbs next manager
  requestId <- maybe (ioError (userError missingRequestId)) pure (lookup requestIdHeader (responseHeaders invocation))
  reply <- parseRequest (postPrefix <> base <> BC.unpack requestId <> responseSuffix)
  let body = RequestBodyLBS (encode (answer site (responseBody invocation)))
  void (httpLbs reply { requestBody = body } manager)

answer :: Site -> BL.ByteString -> Value
answer site raw = either (const unreadable) readable (eitherDecode raw)
 where
 unreadable = wire [] (failure status400)
 readable event = wire (relaysFor site event) (respond site event)

methodReplies :: [(StdMethod, Reply -> Reply)]
methodReplies = [(GET, id), (HEAD, \reply -> reply { replyBody = BL.empty })]

respond :: Site -> Event -> Reply
respond site event = either (const refused) allowed (eventMethod event)
 where
 refused = failure status405
 allowed method = maybe refused ($ serve site event) (lookup method methodReplies)

serve :: Site -> Event -> Reply
serve site event = maybe missing (render site event) file
 where
 missing = failure status404
 route = remoteRoute (eventEntry event)
 file = lookup route [(assetRoute entry, found) | found@(entry, _) <- siteFiles site]

render :: Site -> Event -> (Asset, BL.ByteString) -> Reply
render site event (entry, content) = case assetRewrite entry of
 ShellPage -> found (textBody (remoteHtml (relaysFor site event) (eventEntry event)) content)
 WorkerScript -> found (textBody (stampWorker digest (map snd (siteFiles site))) content)
 InstallManifest -> either (const (failure status500)) found (installManifest (eventPlatform event) content)
 PlainAsset -> found content
 where found = Reply status200 (assetMime entry)

relaysFor :: Site -> Event -> [Text]
relaysFor site event = [E.builtinOrigin relay | relay <- siteRelays site, E.builtinApp relay == Just origin]
 where AppOrigin origin = eventOrigin event

digest :: B.ByteString -> Text
digest = TE.decodeUtf8 . BL.toStrict . BB.toLazyByteString . BB.byteStringHex . SHA.hash

failure :: Status -> Reply
failure status = Reply status plainMime (BL.fromStrict (statusMessage status))

wire :: [Text] -> Reply -> Value
wire relays reply = object
 [ "statusCode" .= statusCode (replyStatus reply)
 , "headers" .= object [K.fromText name .= value | (name, value) <- headers]
 , "body" .= TE.decodeUtf8 (Base64.encode (BL.toStrict (replyBody reply)))
 , "isBase64Encoded" .= True ]
 where headers = (contentTypeHeader, replyMime reply) : (policyHeader, policy relays) : fixedHeaders

policy :: [Text] -> Text
policy relays = T.intercalate policySeparator (fixedDirectives <> [T.unwords (connectDirective : sources)])
 where sources = concatMap (\origin -> [origin, socketOrigin origin]) relays

socketOrigin :: Text -> Text
socketOrigin origin = maybe origin (secureSocket <>) (T.stripPrefix secureWeb origin)

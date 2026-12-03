module Endpoints (Endpoints(..), BuiltinRelay(..), readEndpoints, readEndpointsAt, appFor, pairingOrigin) where

import Data.Aeson
import Data.List (find)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import System.Directory (getCurrentDirectory)
import System.Environment (lookupEnv)
import System.FilePath ((</>))

data BuiltinRelay = BuiltinRelay
 { builtinId :: Text
 , builtinName :: Text
 , builtinOrigin :: Text
 , builtinAvailable :: Bool
 , builtinApp :: Maybe Text
 }

data Endpoints = Endpoints
 { telemetryBase :: String
 , releaseFeed :: String
 , releaseDownloads :: String
 , webView2Installer :: String
 , whisperOrigin :: String
 , relayGuide :: Text
 , builtinRelays :: [BuiltinRelay]
 }

instance FromJSON BuiltinRelay where
 parseJSON = withObject "BuiltinRelay" $ \o ->
  BuiltinRelay <$> o .: "id" <*> o .: "name" <*> o .: "origin" <*> o .: "available" <*> o .:? "app"

instance FromJSON Endpoints where
 parseJSON = withObject "Endpoints" $ \o -> do
  releases <- o .: "releases"
  guides <- o .: "guides"
  Endpoints <$> o .: "telemetry" <*> releases .: "latest" <*> releases .: "downloads" <*> o .: "webview2"
   <*> o .: "whisper" <*> guides .: "relay" <*> o .: "relays"

readEndpoints :: IO Endpoints
readEndpoints = lookupEnv "SAPIENS_REPOSITORY" >>= maybe getCurrentDirectory pure >>= readEndpointsAt

readEndpointsAt :: FilePath -> IO Endpoints
readEndpointsAt runtime = eitherDecodeFileStrict (runtime </> "corpora/endpoints.json") >>= either (ioError . userError) pure

appFor :: [BuiltinRelay] -> Text -> Maybe Text
appFor relays relay = find ((==relay) . builtinOrigin) relays >>= builtinApp

pairingOrigin :: [BuiltinRelay] -> Text -> Text
pairingOrigin relays relay = fromMaybe relay (appFor relays relay)

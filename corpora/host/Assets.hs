module Assets where

import Data.Aeson (Value(String), eitherDecode, encode)
import qualified Data.Aeson.KeyMap as KM
import Data.Char (isDigit)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import Data.List (find, sortOn)
import Data.Maybe (fromMaybe)
import System.FilePath

data Asset = Asset { assetRoute :: Text, assetMime :: Text, assetFile :: FilePath }

data InstallTarget = InstallIos | InstallAndroid | InstallMac | InstallWindows | InstallLinux deriving (Enum, Bounded)

data RemoteEntry = InstallEntry InstallTarget | BetaEntry | FileEntry Text

data AssetRewrite = ShellPage | WorkerScript | InstallManifest | PlainAsset

publicAssets :: [(Text,Text,FilePath)]
publicAssets =
 [("/terms-of-service.html","text/html","app/shell/terms-of-service.html"),
  ("/privacy-policy.html","text/html","app/shell/privacy-policy.html"),
  ("/remote-vendor.js","text/javascript",".build/web/remote-vendor.js"),
  ("/theme.js","text/javascript",".build/web/theme.js"),
  ("/remote-crypto.js","text/javascript",".build/web/remote-crypto.js"),
  ("/voice-worklet.js","text/javascript",".build/web/voice-worklet.js"),
  ("/corpora.css","text/css","app/theme/corpora.css"),
  ("/remote-install.css","text/css","app/theme/remote-install.css"),
  ("/manifest.webmanifest","application/manifest+json","app/shell/remote.webmanifest"),
  ("/workspace/guest.js","text/javascript",".build/web/guest.js"),
  ("/sw.js","text/javascript",".build/web/sw.js"),
  ("/live.css","text/css","app/theme/live.css"),
  ("/workspace/styles.css","text/css","app/theme/styles.css"),
  ("/assets/sapi-theme.css","text/css","app/theme/sapi-theme.css")]
 ++ [("/app-icon-"<>T.pack (show n)<>".png","image/png","app/shell/app-icon-"++show n++".png") | n <- [180,192,512::Int]]
 ++ [("/"<>n<>".svg","image/svg+xml","app/shell/"++T.unpack n++".svg") | n <- ["favicon","favicon-dark","ai-codex","ai-claude","ai-gemini","ai-kimi"]]
asset :: FilePath -> Text -> IO (Maybe (Text,BL.ByteString))
asset root path = traverse (\entry -> (assetMime entry,) <$> assetBytes root entry) (lookupAsset path)

assetBytes :: FilePath -> Asset -> IO BL.ByteString
assetBytes root entry = BL.readFile (root </> assetFile entry)

lookupAsset :: Text -> Maybe Asset
lookupAsset path = find ((==path) . assetRoute) allAssets

allAssets :: [Asset]
allAssets = [Asset p "text/html" "app/shell/index.html" | p <- ["/","/workspace/","/workspace/index.html"]]
 ++ [Asset "/workspace/app.js" "text/javascript" ".build/web/app.js"]
 ++ [Asset "/host-crypto.html" "text/html" "app/shell/host-crypto.html"]
 ++ [Asset "/host-crypto.js" "text/javascript" ".build/web/host-crypto.js"]
 ++ [Asset route mime file | (route,mime,file) <- publicAssets]

shellRoute :: Text
shellRoute = "/"

betaRoute :: Text
betaRoute = "/beta"

workerRoute :: Text
workerRoute = "/sw.js"

manifestRoute :: Text
manifestRoute = "/manifest.webmanifest"

htmlMime :: Text
htmlMime = "text/html"

workerCachePrefix :: Text
workerCachePrefix = "sapiens-shell-"

workerVersionLength :: Int
workerVersionLength = 16

installTargetSlug :: InstallTarget -> Text
installTargetSlug target = case target of
 InstallIos -> "ios"
 InstallAndroid -> "android"
 InstallMac -> "mac"
 InstallWindows -> "windows"
 InstallLinux -> "linux"

installTarget :: Text -> Maybe InstallTarget
installTarget slug = find ((==slug) . installTargetSlug) [minBound..maxBound]

remoteEntry :: Text -> RemoteEntry
remoteEntry path = maybe plain InstallEntry (installTarget (T.dropAround (=='/') path))
 where plain = if path == betaRoute then BetaEntry else FileEntry path

remoteRoute :: RemoteEntry -> Text
remoteRoute requested = case requested of
 InstallEntry _ -> shellRoute
 BetaEntry -> shellRoute
 FileEntry path -> path

assetRewrite :: Asset -> AssetRewrite
assetRewrite entry
 | assetMime entry == htmlMime = ShellPage
 | otherwise = fromMaybe PlainAsset (lookup (assetRoute entry) [(workerRoute,WorkerScript),(manifestRoute,InstallManifest)])

remoteHtml :: [Text] -> RemoteEntry -> Text -> Text
remoteHtml relays requested = installLink requested . T.replace "<body class=" bodyStart
 where
 installLink (InstallEntry target) = T.replace (manifestLink "") (manifestLink ("?platform=" <> installTargetSlug target))
 installLink BetaEntry = id
 installLink (FileEntry _) = id
 manifestLink query = "href=\"" <> manifestRoute <> query <> "\""
 bodyStart = "<body data-remote data-relays=\"" <> attributeText (T.unwords relays) <> "\" class="

attributeText :: Text -> Text
attributeText = T.replace "\"" "&quot;" . T.replace "&" "&amp;"

workerStampRoutes :: [Text]
workerStampRoutes = shellRoute : "/workspace/app.js" : [route | (route,_,_) <- sortOn (\(route,_,_) -> route) publicAssets]

stampWorker :: (B.ByteString -> Text) -> [BL.ByteString] -> Text -> Text
stampWorker digest contents script = case T.splitOn workerCachePrefix script of
 first : rest -> T.intercalate workerCachePrefix (first : map stamp rest)
 [] -> script
 where
 version = T.take workerVersionLength (digest (BL.toStrict (BL.concat contents)))
 stamp piece = maybe piece (version <>) (afterCacheVersion piece)

afterCacheVersion :: Text -> Maybe Text
afterCacheVersion piece = do
 rest <- T.stripPrefix "v" piece
 let (digits,after) = T.span isDigit rest
 if T.null digits then Nothing else Just after

installManifest :: Maybe InstallTarget -> BL.ByteString -> Either String BL.ByteString
installManifest selected content = maybe (Right content) withStart selected
 where
 withStart target = encode . KM.insert "start_url" (String ("/" <> installTargetSlug target)) <$> manifest
 manifest = eitherDecode content :: Either String (KM.KeyMap Value)

textBody :: (Text -> Text) -> BL.ByteString -> BL.ByteString
textBody change = BL.fromStrict . TE.encodeUtf8 . change . TE.decodeUtf8 . BL.toStrict

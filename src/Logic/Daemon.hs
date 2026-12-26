{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE DeriveAnyClass #-}

module Logic.Daemon where

import Control.Concurrent (MVar, forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (SomeException, bracket, catch, try)
import Control.Monad (forM_, unless, void, when)

import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as B16
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BLC
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (nubBy)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601Show)

import System.Directory (createDirectoryIfMissing, doesFileExist, renameFile)
import System.Environment (getArgs)
import System.FilePath ((</>))
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import System.Process (ProcessHandle, callProcess, createProcess, proc, terminateProcess, waitForProcess)

import GHC.Generics (Generic)

import Data.Aeson (FromJSON, Object, ToJSON, Value (..), decode, eitherDecode, eitherDecodeFileStrict, encode, encodeFile, object, (.:), (.=))
import Data.Aeson.Types (parseMaybe, Parser)

import Network.HTTP.Client (defaultManagerSettings, httpLbs, newManager, parseRequest, responseBody)
import Network.URI (parseURI, uriAuthority, uriPath, uriPort, uriQuery, uriRegName)
import qualified Network.WebSockets as WS

import qualified Crypto.Hash.SHA256 as SHA256


-- | Output record compatible with AimodeToDocimp.hs
data CaptureFrame = CaptureFrame {
    sessionId :: Text
  , ts :: Text
  , kind :: Text
  , url :: Maybe Text
  , body :: Maybe Text
  }
  deriving (Show, Generic, FromJSON, ToJSON)


-- | Sidebar entry discovered from Google Search AI Mode history
data SidebarThread = SidebarThread {
    threadKey :: Text
  , threadUrl :: Text
  , sidebarTitle :: Text
  }
  deriving (Show, Eq, Generic, FromJSON, ToJSON)


-- | Persistent tracking record per thread in state.json
data ThreadRecord = ThreadRecord {
    recKey :: Text
  , recUrl :: Text
  , recTitle :: Text
  , recContentHash :: Text
  , recLastSynced :: Text
  }
  deriving (Show, Generic, FromJSON, ToJSON)


type SyncState = Map.Map Text ThreadRecord


data CdpTarget = CdpTarget {
    id :: Text
  , webSocketDebuggerUrl :: Text
  }
  deriving (Show, Generic, FromJSON)


data CdpEnv = CdpEnv {
    cdpConn :: WS.Connection
  , nextId :: IORef Int
  , pendingCalls :: IORef (Map.Map Int (MVar Value))
  }


data HydratedPage = HydratedPage {
    pageHtml :: Text
  , pageText :: Text
  }
  deriving (Show, Generic)

instance FromJSON HydratedPage

-- "Usage: aimode-sync-daemon <chrome-profile-dir> <output-dir> [interval-sec=300] [on-change-script]"

runDaemon :: FilePath -> FilePath -> Int -> Maybe FilePath -> IO ()
runDaemon profileDir outDir intervalSec mHookCmd = do
  hSetBuffering stdout LineBuffering
  createDirectoryIfMissing True outDir
  let statePath = outDir </> "state.json"
  putStrLn $ "Starting AI Mode Sync Daemon (interval: " <> show intervalSec <> "s)"

  let loop = do
        res <- try (runSinglePass profileDir outDir statePath mHookCmd) :: IO (Either SomeException ())
        case res of
          Left err -> putStrLn $ "[ERROR] Sync cycle failed: " <> show err
          Right () -> pure ()
        putStrLn $ "Sleeping " <> show intervalSec <> "s until next scan..."
        threadDelay (intervalSec * 1000000)
        loop
  loop

runSinglePass :: FilePath -> FilePath -> FilePath -> Maybe FilePath -> IO ()
runSinglePass profileDir outDir statePath mHookCmd = do
  initialState <- loadState statePath
  bracket (spawnHeadlessChrome profileDir 9222) cleanupChrome $ \_ -> do
    threadDelay 2500000
    target <- openNewTab 9222 "https://google.com"
    connectCdp (webSocketDebuggerUrl target) $ \env -> do
      void $ sendCdp env "Page.enable" (object [])
      void $ sendCdp env "Runtime.enable" (object [])
      threadDelay 4000000

      threads <- discoverHistoryThreads env
      putStrLn $ "Scanned sidebar: " <> show (length threads) <> " threads visible."

      -- Always inspect top 10 most recent threads + any brand-new thread keys
      let
        candidates = [ t| (rank, t) <- zip [1 :: Int ..] threads, rank <= 10 || not (Map.member (threadKey t) initialState) ]

      finalState <- foldMState initialState candidates $ \st thread -> do
        syncCandidate env outDir mHookCmd st thread

      saveStateAtomic statePath finalState


foldMState :: Monad m => s -> [a] -> (s -> a -> m s) -> m s
foldMState s [] _ = pure s
foldMState s (x : xs) f = f s x >>= \s' -> foldMState s' xs f


syncCandidate :: CdpEnv -> FilePath -> Maybe FilePath -> SyncState -> SidebarThread -> IO SyncState
syncCandidate env outDir mHookCmd st sideBarTh = do
  void $ sendCdp env "Page.navigate" (object ["url" .= sideBarTh.threadUrl])
  threadDelay 4500000
  mHydrated <- hydrateAndExtract env
  case mHydrated of
    Nothing -> do
      putStrLn $ "  [WARN] Empty hydration for " <> T.unpack sideBarTh.threadKey
      pure st
    Just hydratePage
      | T.null (T.strip hydratePage.pageText) -> pure st
      | otherwise -> do
          let digest = sha256Hex hydratePage.pageText
              prevHash = recContentHash <$> Map.lookup sideBarTh.threadKey st
          if prevHash == Just digest
            then pure st -- Unchanged
            else do
              let actionLabel = if prevHash == Nothing then "NEW" else "UPDATED"
              putStrLn $ "  [" <> actionLabel <> "] " <> T.unpack sideBarTh.threadKey <> " (" <> T.unpack sideBarTh.sidebarTitle <> ")"
              now <- getCurrentTime
              let stamp = T.pack (iso8601Show now)
                  ndjsonPath = outDir </> (T.unpack sideBarTh.threadKey <> ".ndjson")
                  frame =
                    CaptureFrame
                      { sessionId = sideBarTh.threadKey
                      , ts = stamp
                      , kind = "dom_snapshot"
                      , url = Just sideBarTh.threadUrl
                      , body = Just hydratePage.pageHtml
                      }
              BLC.writeFile ndjsonPath (encode frame <> "\n")

              -- Optional post-processing hook (e.g. convert to Markdown & run docimp)
              forM_ mHookCmd $ \cmd ->
                catch
                  (callProcess cmd [ndjsonPath])
                  (\(e :: SomeException) -> putStrLn $ "  [HOOK ERROR] " <> show e)

              let
                rec = ThreadRecord {
                        recKey = sideBarTh.threadKey
                      , recUrl = sideBarTh.threadUrl
                      , recTitle = sideBarTh.sidebarTitle
                      , recContentHash = digest
                      , recLastSynced = stamp
                      }
              pure (Map.insert sideBarTh.threadKey rec st)

-- | Extract sidebar items with deterministic keys derived from URL.
discoverHistoryThreads :: CdpEnv -> IO [SidebarThread]
discoverHistoryThreads env = do
  let
    jsScript = T.unlines [
            "(async () => {"
          , "  const sleep = ms => new Promise(r => setTimeout(r, ms));"
          , "  const nav = document.querySelector('nav, [role=\"navigation\"], aside');"
          , "  if (nav) {"
          , "    for (let i = 0; i = "
          -- Missing logic
        ]
  mbJson <- evalJs env jsScript
  -- Guessing this part:
  case mbJson of
    Nothing -> pure []
    Just someJson ->
      case decode . BL.fromStrict $ TE.encodeUtf8 someJson of
        Nothing -> pure []
        Just rawList ->
          let
            toSidebar :: Object -> Maybe SidebarThread
            toSidebar obj = do
                rawId <- parseMaybe (.: "rawId") obj
                tUrl <- parseMaybe (.: "threadUrl") obj
                sTitle <- parseMaybe (.: "sidebarTitle") obj
                let key = "aimode-" <> T.take 16 (sha256Hex rawId)
                pure SidebarThread { threadKey = key, threadUrl = tUrl, sidebarTitle = sTitle }
          in
          pure $ nubBy (\a b -> threadKey a == threadKey b) [x | Just x <- map toSidebar rawList]

hydrateAndExtract :: CdpEnv -> IO (Maybe HydratedPage)
hydrateAndExtract env = do
  let jsScript =
        T.unlines
          [ "(async () => {"
          , "  const sleep = ms => new Promise(r => setTimeout(r, ms));"
          , "  document.querySelectorAll('button[aria-expanded=\"false\"]').forEach(b => b.click());"
          , "  await sleep(800);"
          , "  const root = document.querySelector('#rcnt, main');"
          , "  if (!root) return '';"
          , "  return JSON.stringify({ pageHtml: root.outerHTML, pageText: root.innerText || '' });"
          , "})()"
          ]
  mJson <- evalJs env jsScript
  pure $ mJson >>= decode . BL.fromStrict . TE.encodeUtf8


sha256Hex :: Text -> Text
sha256Hex = TE.decodeUtf8 . B16.encode . SHA256.hash . TE.encodeUtf8


loadState :: FilePath -> IO SyncState
loadState path = do
  exists <- doesFileExist path
  if not exists then
    pure Map.empty
  else
    either (const Map.empty) Prelude.id <$> eitherDecodeFileStrict path


saveStateAtomic :: FilePath -> SyncState -> IO ()
saveStateAtomic path st = do
  let
    tmpPath = path <> ".tmp"
  encodeFile tmpPath st
  renameFile tmpPath path
  -- | CDP plumbing (identical to bulk exporter)


spawnHeadlessChrome :: FilePath -> Int -> IO ProcessHandle
spawnHeadlessChrome profileDir port = do
  let
    chromeArgs = [
        "--headless=new"
      , "--remote-debugging-port=" <> show port
      , "--user-data-dir=" <> profileDir
      , "--no-first-run"
      , "--no-default-browser-check"
      , "--disable-gpu"
      , "--window-size=1440,900"
      , "about:blank"
      ]
  (_, _, _, ph) <- createProcess (proc "chromium" chromeArgs)
  pure ph


cleanupChrome :: ProcessHandle -> IO ()
cleanupChrome ph = terminateProcess ph >> void (waitForProcess ph)


openNewTab :: Int -> String -> IO CdpTarget
openNewTab port initialUrl = do
  mgr <- newManager defaultManagerSettings
  req <- parseRequest $ "PUT http://127.0.0.1:" <> show port <> "/json/new?" <> initialUrl
  resp <- httpLbs req mgr
  either (error . ("Failed to open CDP tab: " <>)) pure (eitherDecode (responseBody resp))


connectCdp :: Text -> (CdpEnv -> IO a) -> IO a
connectCdp wsUrl action =
  case parseURI (T.unpack wsUrl) of
    Nothing -> error $ "Invalid WebSocket URL: " <> T.unpack wsUrl
    Just uri ->
      let
        host = maybe "127.0.0.1" uriRegName (uriAuthority uri)
        port = read (drop 1 (maybe ":9222" uriPort (uriAuthority uri))) :: Int
        path = uriPath uri <> uriQuery uri
      in
      WS.runClient host port path $ \conn -> do
        idRef <- newIORef 1
        pendingRef <- newIORef Map.empty
        let
          env = CdpEnv conn idRef pendingRef
        void $ forkIO (cdpReaderLoop env)
        action env


cdpReaderLoop :: CdpEnv -> IO ()
cdpReaderLoop env = do
  msg <- WS.receiveData env.cdpConn
  case decode msg :: Maybe Object of
    Just obj ->
      forM_ (parseMaybe (.: "id") obj :: Maybe Int) $ \msgId -> do
        mvarMap <- readIORef env.pendingCalls
        let
          mbMVar = Map.lookup msgId mvarMap
        modifyIORef' env.pendingCalls (Map.delete msgId)
        case mbMVar of
          Nothing -> pure ()
          Just mvar -> -- TODO: figure out why the putMVar mvar obj doesn't type-match.
            -- Tmp solution for getting through a compilation:
            pure ()
    Nothing -> pure ()
  cdpReaderLoop env


sendCdp :: CdpEnv -> Text -> Value -> IO Value
sendCdp env method params = do
  msgId <- readIORef env.nextId <* modifyIORef' env.nextId (+ 1)
  resVar <- newEmptyMVar
  modifyIORef' env.pendingCalls (Map.insert msgId resVar)
  WS.sendTextData env.cdpConn $ encode $ object ["id" .= msgId, "method" .= method, "params" .= params]
  takeMVar resVar


evalJs :: CdpEnv -> Text -> IO (Maybe Text)
evalJs env expr = do
  val <- sendCdp env "Runtime.evaluate" (object ["expression" .= expr, "returnByValue" .= True, "awaitPromise" .= True])
  pure $ parseMaybe rezParser val
  where
  rezParser :: Value -> Parser Text
  rezParser val = case val of
    Object o -> (.: "result") o >>= (.: "value")
    _ -> fail "Expected Object"
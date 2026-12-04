{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ViewPatterns #-}

-- |
-- Module      : PostgREST.App
-- Description : PostgREST main application
--
-- This module is in charge of mapping HTTP requests to PostgreSQL queries.
-- Some of its functionality includes:
--
-- - Mapping HTTP request methods to proper SQL statements. For example, a GET request is translated to executing a SELECT query in a read-only TRANSACTION.
-- - Producing HTTP Headers according to RFCs.
-- - Content Negotiation
module PostgREST.App
  ( postgrest
  , run
  , ServeHooks (..)
  , serve
  )
where

import Control.Monad.Except (liftEither)
import Control.Monad.Writer
import Data.Either.Combinators (mapLeft, whenLeft)
import Data.IORef (atomicWriteIORef, newIORef, readIORef)
import Data.Streaming.Network
  ( HostPreference
  , bindPortGenEx
  , bindPortTCP
  )
import Data.String (IsString (..), String)
import GHC.Conc (ThreadStatus (..), threadStatus)
import GHC.IO.Exception (IOErrorType (..))
import GHC.Weak
import Network.HTTP.Types.Header (hVary, hWarning)
import Network.Wai.Handler.Warp
  ( defaultSettings
  , setBeforeMainLoop
  , setHost
  , setOnException
  , setOnExceptionResponse
  , setPort
  , setServerName
  )
import Protolude hiding (Handler)
import System.Directory (doesPathExist)
import System.IO.Error (ioeGetErrorType)
import System.Posix.Types (FileMode)

import Data.ByteString.Char8 qualified as BS
import Data.List qualified as L
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Network.HTTP.Types qualified as HTTP
import Network.Socket qualified as NS
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Network.Wai.Header qualified as WaiHeader

import PostgREST.ApiRequest (ApiRequest (..), RequestValues (..))
import PostgREST.AppState (AppState)
import PostgREST.AppState.Reload (runListener)
import PostgREST.Auth.Types (AuthResult (..))
import PostgREST.Config (AppConfig (..))
import PostgREST.Error (Error, errorResponseFor)
import PostgREST.Network (resolveSocketToAddress)
import PostgREST.Observation (Observation (..), ObservationHandler)
import PostgREST.Response.Performance (Metric (..), NoTimer (..), Timer (..), newServerTimer, serverTimingHeader, timed)
import PostgREST.SchemaCache (SchemaCache (..))
import PostgREST.Unix (createAndBindDomainSocket)
import PostgREST.Version (docsVersion, prettyVersion)

import PostgREST.Admin qualified as Admin
import PostgREST.ApiRequest qualified as ApiRequest
import PostgREST.AppState qualified as AppState
import PostgREST.Auth qualified as Auth
import PostgREST.Cors qualified as Cors
import PostgREST.Error qualified as Error
import PostgREST.MainTx qualified as MainTx
import PostgREST.Plan qualified as Plan
import PostgREST.Query qualified as Query
import PostgREST.Response qualified as Response
import PostgREST.Unix qualified as Unix (installSignalHandlers)

run :: AppState -> IO ()
run appState = do
  conf@AppConfig{configServerReusePort} <- AppState.getConfig appState

  serve conf $
    ServeHooks
      { hooksObserver = observer,
        hooksReloadSchemaCaches = AppState.schemaCacheLoader appState,
        hooksReloadConfigs = AppState.readInDbConfig False appState,
        hooksAdminApp = Admin.admin appState,
        hooksBeforeBind = do
          runListener appState

          -- Kick off and wait for the initial SchemaCache load before creating the
          -- main API socket.
          AppState.schemaCacheLoader appState
          if configServerReusePort then
            AppState.waitForSchemaCacheLoaded appState
          else
            AppState.waitForSchemaCacheInit appState,
        hooksApp = postgrest appState
      }
  where
    observer = AppState.getObserver appState

-- | What an application needs to be served
data ServeHooks = ServeHooks
  { hooksObserver :: ObservationHandler,
    -- | Runs on SIGUSR1
    hooksReloadSchemaCaches :: IO (),
    -- | Runs on SIGUSR2
    hooksReloadConfigs :: IO (),
    -- | The admin application, given a check whether the main application is live
    hooksAdminApp :: IO Bool -> Wai.Application,
    -- | Runs before the main socket is bound
    hooksBeforeBind :: IO (),
    hooksApp :: Wai.Application
  }

-- | Serve an application with the main and admin sockets, the signal handlers and Warp.
-- The calling thread is the main one: the admin server reports whether it's running, and a
-- crash of the admin server kills it.
serve :: AppConfig -> ServeHooks -> IO ()
serve conf ServeHooks{..} = do
  mainThreadIdRef <- mkWeakThreadId =<< myThreadId
  mainSocketRef <- newIORef Nothing
  let
    killMainThread = deRefWeak mainThreadIdRef >>= traverse_ killThread
    setMainSocketRef = atomicWriteIORef mainSocketRef . Just
    clearMainSocketRef = atomicWriteIORef mainSocketRef Nothing

  bracket (initAdminServerSocket conf) ensureSocketClosed $ \adminSocket -> do
    let closeSockets = do
          ensureSocketClosed adminSocket
          ensureSocketClosed =<< readIORef mainSocketRef
    Unix.installSignalHandlers observer closeSockets hooksReloadSchemaCaches hooksReloadConfigs

    Admin.runAdmin observer killMainThread conf adminSocket (serverSettings conf) $
      hooksAdminApp (checkMainAppLive (readIORef mainSocketRef) mainThreadIdRef)

    hooksBeforeBind

    bracket (initServerSocket conf) NS.close $ \mainSocket -> do
      let app = hooksApp

      address <- resolveSocketToAddress mainSocket

      let appServerSettings =
            serverSettings conf
              & setPort (configServerPort conf)
              & setOnException onWarpException
              & setOnExceptionResponse (onWarpExceptionResponse conf)
              & setBeforeMainLoop (setMainSocketRef mainSocket *> observer (AppServerAddressObs address))

      Warp.runSettingsSocket appServerSettings mainSocket app
        `finally` clearMainSocketRef
  where
    observer = hooksObserver

    ensureSocketClosed = foldMap NS.close

    onWarpException :: Maybe Wai.Request -> SomeException -> IO ()
    onWarpException _ ex =
      when (shouldDisplayException ex) $
        observer $
          WarpServerObs $
            show ex

    onWarpExceptionResponse :: AppConfig -> SomeException -> Wai.Response
    onWarpExceptionResponse conf ex = errorResponseFor (configClientErrorVerbosity conf) (Error.InternalServerErr $ Error.WarpServerError ex)

    -- Similar to wai defaultShouldDisplayException in
    -- https://github.com/yesodweb/wai//blob/8c3882c60f6abe043889fc20c7efd3fa9747fa4a/warp/Network/Wai/Handler/Warp/Settings.hs#L251-L258
    -- but without omitting AsyncException since it's important to log for ThreadKilled, StackOverflow and other cases.
    -- We want to reuse this to avoid flooding the logs for some transient failure cases.
    shouldDisplayException :: SomeException -> Bool
    shouldDisplayException se
      | Just (_ :: Warp.InvalidRequest) <- fromException se = False
      | Just (ioeGetErrorType -> et) <- fromException se, et == ResourceVanished || et == InvalidArgument = False
      | otherwise = True

serverSettings :: AppConfig -> Warp.Settings
serverSettings AppConfig{..} =
  defaultSettings
    & setHost (fromString $ toS configServerHost)
    & setServerName ("postgrest/" <> prettyVersion)

-- | PostgREST application
postgrest :: AppState.AppState -> Wai.Application
postgrest appState =
  traceHeaderMiddleware appState
    . Cors.middleware appState
    $ \req respond -> do
      appConf@AppConfig{..} <- AppState.getConfig appState -- the config must be read again because it can reload
      maybeSchemaCache <- AppState.getSchemaCache appState

      let
        handleError = fmap (either (Error.errorResponseFor configClientErrorVerbosity) identity)

        -- GHC specialises this for each Timer, so timing costs nothing when disabled
        respondWith :: (Timer t) => RequestCtx t -> IO Wai.Response
        respondWith ctx@RequestCtx{ctxTimer} = do
          -- writer to save authRole (uses `tell` for this and `getLast` to obtain it)
          -- has to be before runExceptT to make sure role is not lost on error
          (response, authRole) <- runWriterT . handleError . runExceptT $ do
            authResult@AuthResult{..} <-
              timed ctxTimer Jwt $
                Auth.getAuthResult appState $
                  ApiRequest.userBearerAuth req

            tell $ pure authRole

            postgrestResponse appState appConf maybeSchemaCache ctx authResult req

          AppState.getObserver appState $ genResponseObs (getLast authRole) req response

          -- the timings of the steps run so far, also on errors
          timings <- recordedTimings ctxTimer
          pure $ Wai.mapResponseHeaders (++ maybeToList (serverTimingHeader timings)) response

      response <-
        if configServerTimingEnabled then
          newServerTimer >>= respondWith . RequestCtx
        else
          respondWith $ RequestCtx NoTimer

      delay <- AppState.getNextDelay appState
      respond =<< addRetryHint delay appState response
  where
    -- TODO WaiHeader.contentLength does a lookup everytime, see: https://hackage.haskell.org/package/wai-extra-3.1.17/docs/src/Network.Wai.Header.html#contentLength
    -- It might be possible to gain some perf by returning the response length from `postgrestResponse`. We calculate the length manually on Response.hs.
    genResponseObs :: Maybe ByteString -> Wai.Request -> Wai.Response -> Observation
    genResponseObs user req resp =
      ResponseObs user req (Wai.responseStatus resp) (WaiHeader.contentLength $ Wai.responseHeaders resp)

-- | The state of a request shared by its steps
newtype RequestCtx t = RequestCtx
  { ctxTimer :: t
  }

postgrestResponse
  :: (MonadError Error m, MonadIO m, Timer t)
  => AppState.AppState
  -> AppConfig
  -> Maybe SchemaCache
  -> RequestCtx t
  -> AuthResult
  -> Wai.Request
  -> m Wai.Response
postgrestResponse appState conf@AppConfig{..} maybeSchemaCache RequestCtx{ctxTimer} authResult@AuthResult{..} req = do
  let observer = AppState.getObserver appState

  sCache <-
    case maybeSchemaCache of
      Just sCache ->
        return sCache
      Nothing -> do
        liftIO $ observer SchemaCacheEmptyObs
        throwError Error.NoSchemaCacheError

  let prefs = ApiRequest.userPreferences conf req

  body <- liftIO $ Wai.strictRequestBody req
  pgVer <- liftIO $ AppState.getPgVersion appState

  (apiReq@ApiRequest{..}, requestValues@RequestValues{..}) <- timed ctxTimer Parse $ liftEither . mapLeft Error.ApiRequestErr $ ApiRequest.userApiRequest conf prefs req body pgVer
  plan <- timed ctxTimer Plan $ liftEither $ Plan.actionPlan iAction conf apiReq sCache

  let
    warnings = Plan.legacyWarnings plan
    legacyWarnMsg = "Embedded resource was referenced by relation name even though it has an alias. This is deprecated and will stop working in a future release."
    legacyWarnHint = let replacement (relName, alias) = "`" <> relName <> "` to `" <> alias <> "`" in T.intercalate ", " (replacement <$> warnings)
    shouldShowWarnings = configUrlUseLegacyTargetNames && not (null warnings)

  liftIO $
    when shouldShowWarnings $
      observer $
        LegacyTargetNameWarningObs (legacyWarnMsg, legacyWarnHint) vMethod (vPath <> Wai.rawQueryString req) -- TODO maybe store rawQueryString in RequestValues for consistency
  let
    mainQ = Query.mainQuery pgVer plan conf apiReq requestValues authResult configDbPreRequest
    tx = MainTx.mainTx mainQ conf authResult apiReq plan sCache
    obsQuery s = when configLogQuery $ observer $ QueryObs mainQ s

  txResult <- timed ctxTimer Transaction $ do
    case tx of
      MainTx.NoDbTx r -> pure r
      MainTx.DbTx dbSession -> do
        dbRes <- liftIO $ AppState.usePool appState dbSession
        let eitherResp = join $ mapLeft (Error.PgErr . Error.PgError (Just authRole /= configDbAnonRole)) dbRes

        -- TODO: we use obsQuery twice, one here and one below because in case of an error with the usePool above, the request will finish here and return an error message.
        -- This is because of a combination of ExceptT + our Error module which has Wai.responseLBS.
        -- This needs refactoring so only the below obsQuery is used.
        liftIO $ whenLeft eitherResp $ obsQuery . Error.status
        liftEither eitherResp

  resp <- timed ctxTimer Response $ do
    let
      response = Response.actionResponse txResult apiReq requestValues (T.decodeUtf8 prettyVersion, docsVersion) conf sCache
      status' = either Error.status Response.pgrstStatus response

    -- TODO: see above obsQuery, only this obsQuery should remain after refactoring (because the QueryObs depends on the status)
    liftIO $ obsQuery status'
    liftEither response

  let warnHdrMsgs = if shouldShowWarnings then Just (legacyWarnMsg, legacyWarnHint) else Nothing

  return $ toWaiResponse warnHdrMsgs resp
  where
    toWaiResponse :: Maybe (Text, Text) -> Response.PgrstResponse -> Wai.Response
    toWaiResponse warnMsgs (Response.PgrstResponse st hdrs bod) =
      Wai.responseLBS st (hdrs ++ warningHeaders warnMsgs ++ [varyHeader | not $ varyHeaderPresent hdrs]) bod

    varyHeader :: HTTP.Header
    varyHeader = (hVary, "Accept, Prefer, Range")

    varyHeaderPresent :: [HTTP.Header] -> Bool
    varyHeaderPresent = any (\(h, _v) -> h == hVary)

    warningHeaders :: Maybe (Text, Text) -> [HTTP.Header]
    warningHeaders Nothing = []
    warningHeaders (Just (msg, hint)) =
      let
        warnMsg = msg <> " Update " <> hint <> " in query string filters, orders or limits."
        pgrstVer = "PostgRESTv" <> BS.filter (/= ' ') prettyVersion
      in
        [(hWarning, "299 " <> pgrstVer <> " \"" <> encodeUtf8 warnMsg <> "\"")]

traceHeaderMiddleware :: AppState -> Wai.Middleware
traceHeaderMiddleware appState app req respond = do
  conf <- AppState.getConfig appState

  case configServerTraceHeader conf of
    Nothing -> app req respond
    Just hdr ->
      let hdrVal = L.lookup hdr $ Wai.requestHeaders req
      in  app req (respond . Wai.mapResponseHeaders ([(hdr, fromMaybe mempty hdrVal)] ++))

addRetryHint :: Int -> AppState -> Wai.Response -> IO Wai.Response
addRetryHint delay appState response = do
  let h = ("Retry-After", BS.pack $ show delay)
  unavail <- isServiceUnavailable response
  return $ Wai.mapResponseHeaders (\hs -> if unavail then h : hs else hs) response
  where
    -- If service is unavailable, update the delay with exponential backoff
    -- with maximum of 32 seconds delay, else reset it to 1.
    -- Note that we only reset if the delay is not already 1, to avoid
    -- unnecessary writes.
    isServiceUnavailable :: Wai.Response -> IO Bool
    isServiceUnavailable resp = do
      let unavailable = Wai.responseStatus resp == HTTP.status503
      if unavailable then
        when (delay < 32) $ AppState.putNextDelay appState (delay * 2)
      else
        when (delay /= 1) $ AppState.putNextDelay appState 1
      return unavailable

initSocket :: (Applicative f, Traversable f) => Maybe String -> FileMode -> Text -> f Int -> (Int -> HostPreference -> IO NS.Socket) -> IO (f NS.Socket)
initSocket unixSocket unixSocketMode tcpHost tcpPort bindTCP =
  maybe initTCPSocket initDomainSocket unixSocket
  where
    initTCPSocket = traverse (`bindTCP` (fromString $ T.unpack tcpHost)) tcpPort
    -- I'm not using `streaming-commons`' bindPath function here because it's not defined for Windows,
    -- but we need to have runtime error if we try to use it in Windows, not compile time error
    initDomainSocket = fmap pure . (`createAndBindDomainSocket` unixSocketMode)

initServerSocket :: AppConfig -> IO NS.Socket
initServerSocket AppConfig{..} =
  runIdentity
    <$> initSocket
      configServerUnixSocket
      configServerUnixSocketMode
      configServerHost
      (pure configServerPort)
      (if configServerReusePort then bindPortTCPWithReusePort else bindPortTCP)

initAdminServerSocket :: AppConfig -> IO (Maybe NS.Socket)
initAdminServerSocket AppConfig{..} =
  initSocket
    configAdminServerUnixSocket
    configAdminServerUnixSocketMode
    configAdminServerHost
    configAdminServerPort
    bindPortTCP

bindPortTCPWithReusePort :: Int -> HostPreference -> IO NS.Socket
bindPortTCPWithReusePort port hostPreference =
  bindPortGenEx [(NS.ReusePort, 1)] NS.Stream port hostPreference >>= listenSocket
  where
    listenSocket sock = NS.listen sock (max 2048 NS.maxListenQueue) $> sock

checkMainAppLive :: IO (Maybe NS.Socket) -> Weak ThreadId -> IO Bool
checkMainAppLive getMainSocket mainThreadIdRef =
  handle (\(_ :: IOException) -> pure False) $
    checkMainThread <&&> checkSocket
  where
    checkSocket =
      getMainSocket
        >>= maybe
          (pure False)
          ( NS.getSocketName >=> \case
              -- in case of unix socket, check if it still exists
              NS.SockAddrUnix fp -> doesPathExist fp
              _ -> pure True
          )
    checkMainThread =
      deRefWeak mainThreadIdRef
        >>= maybe
          (pure False)
          (fmap isRunning . threadStatus)
    isRunning = \case
      ThreadRunning -> True
      ThreadBlocked _ -> True
      _ -> False

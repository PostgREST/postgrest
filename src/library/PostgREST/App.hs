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
  )
where

import Control.Monad.Except (liftEither)
import Control.Monad.Writer
import Data.Either.Combinators (mapLeft)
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
import PostgREST.ApiRequest.Types (Action (ActDb), DbAction (ActRelationRead), SelectItem (..))
import PostgREST.AppState (AppState)
import PostgREST.AppState.Reload (runListener)
import PostgREST.Auth.Types (AuthResult (..))
import PostgREST.Catalog.Identifiers (QualifiedIdentifier)
import PostgREST.Config (AppConfig (..))
import PostgREST.Config.PgVersion (PgVersion)
import PostgREST.Error (Error, errorResponseFor)
import PostgREST.Network (resolveSocketToAddress)
import PostgREST.Observation (Observation (..))
import PostgREST.Response.Performance (Metric (..), NoTimer (..), Timer (..), newServerTimer, serverTimingHeader, timed)
import PostgREST.SchemaCache (ReadScope (..), SchemaCache (..), loadSchemaCacheForActRelationRead)
import PostgREST.Unix (createAndBindDomainSocket)
import PostgREST.Version (docsVersion, prettyVersion)

import PostgREST.Admin qualified as Admin
import PostgREST.ApiRequest qualified as ApiRequest
import PostgREST.ApiRequest.QueryParams qualified as QueryParams
import PostgREST.AppState qualified as AppState
import PostgREST.Auth qualified as Auth
import PostgREST.Cors qualified as Cors
import PostgREST.Error qualified as Error
import PostgREST.MainTx qualified as MainTx
import PostgREST.Plan qualified as Plan
import PostgREST.Query qualified as Query
import PostgREST.Response qualified as Response
import PostgREST.Unix qualified as Unix (installSignalHandlers)

run :: AppState -> Weak ThreadId -> IO ()
run appState mainThreadIdRef = do
  conf@AppConfig{configServerReusePort} <- AppState.getConfig appState

  mainSocketRef <- newIORef Nothing
  let
    setMainSocketRef = atomicWriteIORef mainSocketRef . Just
    clearMainSocketRef = atomicWriteIORef mainSocketRef Nothing

  bracket (initAdminServerSocket conf) ensureSocketClosed $ \adminSocket -> do
    let closeSockets = do
          ensureSocketClosed adminSocket
          ensureSocketClosed =<< readIORef mainSocketRef
    Unix.installSignalHandlers observer closeSockets (AppState.schemaCacheLoader appState) (AppState.readInDbConfig False appState)

    Admin.runAdmin appState adminSocket (checkMainAppLive (readIORef mainSocketRef) mainThreadIdRef) (serverSettings conf)

    runListener appState

    -- Kick off and wait for the initial SchemaCache load before creating the
    -- main API socket.
    AppState.schemaCacheLoader appState
    if configServerReusePort then
      AppState.waitForSchemaCacheLoaded appState
    else
      AppState.waitForSchemaCacheInit appState

    bracket (initServerSocket conf) NS.close $ \mainSocket -> do
      let app = postgrest appState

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
    observer = AppState.getObserver appState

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

  body <- liftIO $ Wai.strictRequestBody req
  pgVer <- liftIO $ AppState.getPgVersion appState

  (apiReq@ApiRequest{..}, requestValues@RequestValues{..}) <- timed ctxTimer Parse $ liftEither . mapLeft Error.ApiRequestErr $ ApiRequest.userApiRequest conf req body pgVer

  -- plan execution
  (plan, mainQ, txResult) <- case iAction of
    ActDb (ActRelationRead qi _) ->
      perRequest pgVer requestValues apiReq qi
    _ -> do
      (p, q, tx) <- planSession pgVer requestValues apiReq sCache
      (p,q,) <$> execute tx

  -- asemble and log warnings
  let
    maybeLegacyWarning = Plan.legacyWarning conf plan
    maybeDisallowedCountWarning = Plan.disallowedCountWarning conf iPreferences
    warningObservations =
      catMaybes
        [ LegacyTargetNameWarningObs vMethod (vPath <> Wai.rawQueryString req) <$> maybeLegacyWarning, -- TODO maybe store rawQueryString in RequestValues for consistency
          DisallowedCountWarningObs . fst <$> maybeDisallowedCountWarning
        ]
    addWarningAndVaryHeaders = Response.addWarningAndVaryHeaders prettyVersion (catMaybes [maybeLegacyWarning, maybeDisallowedCountWarning])
  traverse_ (liftIO . observer) warningObservations

  -- assemble and send response
  resp <- addWarningAndVaryHeaders <$> respond apiReq requestValues mainQ txResult
  pure $ toWaiResponse resp
  where
    planSession :: (MonadError Error m, MonadIO m) => PgVersion -> RequestValues -> ApiRequest -> SchemaCache -> m (Plan.ActionPlan, Query.MainQuery, MainTx.MainTx)
    planSession pgVer requestValues apiReq sCache = do
      plan <- timed ctxTimer Plan $ liftEither $ Plan.actionPlan (iAction apiReq) conf apiReq sCache
      let
        mainQ = Query.mainQuery pgVer plan conf apiReq requestValues authResult configDbPreRequest
        tx = MainTx.mainTx mainQ conf authResult (iPreferences apiReq) plan
      pure (plan, mainQ, tx)

    toPgError =
      let isAuthenticated = Just authRole /= configDbAnonRole
      in  Error.PgErr . Error.PgError isAuthenticated

    perRequest
      :: (MonadError Error m, MonadIO m)
      => PgVersion
      -> RequestValues
      -> ApiRequest
      -> QualifiedIdentifier
      -> m (Plan.ActionPlan, Query.MainQuery, Either Error MainTx.DbResult)
    perRequest pgVer requestValues apiReq qi = do
      res <- liftIO $ AppState.usePool appState $ do
        sCache <- loadSchemaCacheForActRelationRead pgVer conf $ readScope apiReq qi
        runExceptT $ do
          (p, q, tx) <- planSession pgVer requestValues apiReq sCache
          (p,q,) <$> timed ctxTimer Transaction (lift $ MainTx.runMainTx toPgError tx)
      liftEither . join $ mapLeft toPgError res

    execute :: (MonadError Error m, MonadIO m) => MainTx.MainTx -> m (Either Error MainTx.DbResult)
    execute tx = timed ctxTimer Transaction $
      case tx of
        MainTx.NoDbTx r -> pure (Right r)
        MainTx.DbTx dbSession -> do
          let executeSession = liftIO $ AppState.usePool appState dbSession
          join . mapLeft toPgError <$> executeSession

    respond :: (MonadError Error m, MonadIO m) => ApiRequest -> RequestValues -> Query.MainQuery -> Either Error MainTx.DbResult -> m Response.PgrstResponse
    respond apiReq requestValues mainQ txResult = do
      let
        response = txResult >>= \r -> Response.actionResponse r apiReq requestValues (T.decodeUtf8 prettyVersion, docsVersion) conf
        status' = either Error.status Response.pgrstStatus response
        -- the response step only happens when the transaction succeeded
        timeResponse = if isRight txResult then timed ctxTimer Response else identity
      timeResponse $ do
        liftIO $ obsQuery mainQ status'
        liftEither response

    obsQuery :: Query.MainQuery -> HTTP.Status -> IO ()
    obsQuery mainQ = when configLogQuery . AppState.getObserver appState . QueryObs mainQ

    toWaiResponse :: Response.PgrstResponse -> Wai.Response
    toWaiResponse (Response.PgrstResponse st hdrs bod) =
      Wai.responseLBS st hdrs bod

traceHeaderMiddleware :: AppState -> Wai.Middleware
traceHeaderMiddleware appState app req respond = do
  conf <- AppState.getConfig appState

  case configServerTraceHeader conf of
    Nothing -> app req respond
    Just hdr ->
      let hdrVal = L.lookup hdr $ Wai.requestHeaders req
      in  app req (respond . Wai.mapResponseHeaders ([(hdr, fromMaybe mempty hdrVal)] ++))

-- | The request data needed to scope down the schema cache for a read: the target, every embed name and hint
-- in the select tree (at all levels) and the accepted media types
readScope :: ApiRequest -> QualifiedIdentifier -> ReadScope
readScope ApiRequest{iQueryParams, iAcceptMediaType} qi =
  ReadScope
    { rsTarget = qi,
      rsNames = ordNub $ concatMap (concatMap itemNames . toList) (QueryParams.qsSelect iQueryParams),
      rsMediaTypes = iAcceptMediaType
    }
  where
    itemNames = \case
      SelectRelation{selRelation, selHint} -> selRelation : maybeToList selHint
      SpreadRelation{selRelation, selHint} -> selRelation : maybeToList selHint
      SelectField{} -> []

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

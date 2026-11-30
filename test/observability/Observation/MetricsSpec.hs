{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MonadComprehensions #-}
{-# LANGUAGE NamedFieldPuns #-}

module Observation.MetricsSpec where

import Data.List (lookup)
import Network.Wai (Application)
import Prometheus (Info (..), SampleGroup (..), getCounter, getVectorWith)
import Protolude
import Test.Hspec (SpecWith, describe, it, shouldBe)
import Test.Hspec.Wai (getState)

import ObsHelper
import PostgREST.Config (AppConfig (configDbPoolAcquisitionTimeout, configDbPoolSize, configDbSchemas))
import PostgREST.Metrics (MetricsState (..))
import PostgREST.Metrics.Pool (ConnStats (..), PoolMetrics (..), connectionCounts)
import PostgREST.Metrics.SchemaCache (SchemaCacheMetrics (..))
import PostgREST.Metrics.Types (MetricsModule (MetricsModule, moduleSamples))
import PostgREST.Observation

import Hasql.Pool.Observation qualified as SQL
import PostgREST.AppState qualified as AppState

data TestError = TestError deriving (Eq, Show)

instance Exception TestError

spec :: SpecWith (SpecState, Application)
spec = describe "Server started with metrics enabled" $ do
  it "Should sample the metrics of the AppState" $ do
    SpecState{specAppState = appState} <- getState
    names <- liftIO $ fmap (\(SampleGroup info _ _) -> metricName info) <$> AppState.sampleMetrics appState
    -- a vector is only sampled once it has a label, e.g. after a schema cache load
    liftIO $
      filter (/= "pgrst_schema_cache_loads_total") names
        `shouldBe` [ "pgrst_db_pool_timeouts_total",
                     "pgrst_db_pool_available",
                     "pgrst_db_pool_waiting",
                     "pgrst_db_pool_wait_time_seconds",
                     "pgrst_db_pool_max",
                     "pgrst_schema_cache_query_time_seconds",
                     "pgrst_schema_cache_last_reload_successful",
                     "pgrst_jwt_cache_requests_total",
                     "pgrst_jwt_cache_hits_total",
                     "pgrst_jwt_cache_evictions_total"
                   ]

  it "Should update pgrst_schema_cache_loads_total[SUCCESS]" $ do
    SpecState{specAppState = appState, specMetrics = MetricsState{schemaCacheMetrics = metrics}, specObsChan} <- getState
    let waitFor = waitForObs specObsChan

    liftIO
      $ checkState'
        metrics
        [ schemaCacheLoads "SUCCESS" (+ 1)
        ]
      $ do
        AppState.schemaCacheLoader appState
        waitFor (1 * sec) "SchemaCacheLoadedObs" $ \x -> [o | o@(SchemaCacheLoadedObs{}) <- pure x]

  it "Should update pgrst_schema_cache_loads_total[ERROR]" $ do
    SpecState{specAppState = appState, specMetrics = MetricsState{schemaCacheMetrics = metrics}, specObsChan} <- getState
    let waitFor = waitForObs specObsChan

    liftIO
      $ checkState'
        metrics
        [ schemaCacheLoads "FAIL" (+ 1),
          schemaCacheLoads "SUCCESS" (+ 1)
        ]
      $ do
        AppState.getConfig appState >>= \prev -> do
          AppState.putConfig appState $ prev{configDbSchemas = pure "bad_schema"}
          AppState.schemaCacheLoader appState
          waitFor (1 * sec) "SchemaCacheErrorObs" $ \x -> [o | o@(SchemaCacheErrorObs{}) <- pure x]
          AppState.putConfig appState prev

        -- wait up to 2 secs so that retry can happen
        waitFor (2 * sec) "SchemaCacheLoadedObs" $ \x -> [o | o@(SchemaCacheLoadedObs{}) <- pure x]

  it "Should debounce schema cache loads" $ do
    SpecState{specAppState = appState, specMetrics = MetricsState{schemaCacheMetrics = metrics}, specObsChan} <- getState
    let waitFor = waitForObs specObsChan

    liftIO
      $ checkState'
        metrics
        [ -- we expect exactly 2 successful schema cache loads
          schemaCacheLoads "FAIL" (+ 0),
          schemaCacheLoads "SUCCESS" (+ 2)
        ]
      $ do
        AppState.schemaCacheLoader appState
        -- at this moment there is no dedicated observation emited
        -- when schema cache load starts
        -- so we wait for DBConnectedObs which is emited right after successful
        -- PostgreSQL version query during schema cache loading
        waitFor (1 * sec) "DBConnectedObs" $ \x -> [o | o@(DBConnectedObs{}) <- pure x]
        -- request schema cache load multiple times
        -- all of them should be handled by a single schema cache load
        replicateM_ 100 (AppState.schemaCacheLoader appState)
        -- wait for two expected SchemaCacheLoadedObs events
        replicateM_ 2 $ waitFor (1 * sec) "SchemaCacheLoadedObs" $ \x -> [o | o@(SchemaCacheLoadedObs{}) <- pure x]
        -- wait 1 sec to make sure we capture all potential schema cache loads
        -- (there should be none but we need to verify that)
        threadDelay $ 1 * sec

  it "Should track wait completed when there is pool contention" $ do
    SpecState{specAppState = appState, specMetrics = MetricsState{poolMetrics = metrics}, specObsChan} <- getState
    let waitFor = waitForObs specObsChan

    liftIO
      $ checkState'
        metrics
        [ expectHistogramSatisfy @"poolWaitTimeSeconds" (>)
        ]
      $ do
        holdPoolSlots
          appState
          ( \holdSlot releaseSlots -> do
              let poolSize = configDbPoolSize testCfg
              -- exhaust the pool
              replicateM_ poolSize holdSlot
              replicateM_ poolSize $ waitFor (1 * sec) "InUseConnectionStatus" $ \x -> [o | o@(HasqlPoolObs (SQL.ConnectionObservation _ SQL.InUseConnectionStatus)) <- pure x]

              -- request one more connection so we have contention to observe ConnectionWaitCompletedStatus
              holdSlot
              waitFor (1 * sec) "PoolRequest" $ \x -> [o | o@(HasqlPoolObs SQL.PoolRequest) <- pure x]

              releaseSlots
              waitFor (1 * sec) "ConnectionWaitCompletedStatus" $ \x -> [o | o@(HasqlPoolObs (SQL.ConnectionWaitCompletedStatus _)) <- pure x]
          )

  it "Should decrement poolWaiting gauge as soon as connection is acquired (before executing session)" $ do
    SpecState{specAppState = appState, specMetrics = MetricsState{metricsModule = MetricsModule{moduleSamples = metrics}}, specObsChan} <- getState
    liftIO
      $ checkState'
        metrics
        [ expectGaugeFromSampleGroups "pgrst_db_pool_waiting" (+ 0)
        ]
      $ do
        holdPoolSlots
          appState
          ( \holdSlot releaseSlots -> do
              let waitFor = waitForObs specObsChan
              holdSlot
              waitFor (1 * sec) "PoolRequest" $ \x -> [o | o@(HasqlPoolObs SQL.PoolRequest) <- pure x]

              waitFor (1 * sec) "PoolRequestFullfilled" $ \x -> [o | o@(HasqlPoolObs SQL.PoolRequestFullfilled) <- pure x]

              releaseSlots
              waitFor (1 * sec) "ReadyForUseConnectionStatus" $ \x -> [o | o@(HasqlPoolObs (SQL.ConnectionObservation _ (SQL.ReadyForUseConnectionStatus _))) <- pure x]
          )

  it "Should decrement poolWaiting gauge even when the thread times out" $ do
    SpecState{specAppState = appState, specMetrics = MetricsState{metricsModule = MetricsModule{moduleSamples = metrics}}, specObsChan} <- getState
    liftIO
      $ checkState'
        metrics
        [ expectGaugeFromSampleGroups "pgrst_db_pool_waiting" (+ 0)
        ]
      $ do
        holdPoolSlots
          appState
          ( \holdSlot releaseSlots -> do
              let
                waitFor = waitForObs specObsChan
                poolSize = configDbPoolSize testCfg
                poolAcquisitionTimeout = configDbPoolAcquisitionTimeout testCfg

              -- exhaust the pool
              replicateM_ poolSize holdSlot
              replicateM_ poolSize $ waitFor (1 * sec) "InUseConnectionStatus" $ \x -> [o | o@(HasqlPoolObs (SQL.ConnectionObservation _ SQL.InUseConnectionStatus)) <- pure x]

              -- request one more connection so we have a connection timing out
              holdSlot
              waitFor (1 * sec) "PoolRequest" $ \x -> [o | o@(HasqlPoolObs SQL.PoolRequest) <- pure x]

              waitFor ((1 + poolAcquisitionTimeout) * sec) "PoolRequestFullfilled" $ \x -> [o | o@(HasqlPoolObs SQL.PoolRequestFullfilled) <- pure x]
              releaseSlots
              waitFor (1 * sec) "ReadyForUseConnectionStatus" $ \x -> [o | o@(HasqlPoolObs (SQL.ConnectionObservation _ (SQL.ReadyForUseConnectionStatus _))) <- pure x]
          )

  -- The test verifies we properly count in use connections
  -- The idea is to fork a worker thread that
  -- borrows connection from the pool and waits for a signal to release it
  -- Main thread checks that
  -- in use connections counter is incremented by worker
  -- then it signals the worker to release the connection
  -- and finally verifies that in use connection counter is back to original value
  it "Should track in use connections" $ do
    SpecState{specAppState = appState, specMetrics = MetricsState{poolMetrics = metrics}, specObsChan} <- getState
    let waitFor = waitForObs specObsChan

    liftIO
      $ checkState'
        metrics
        [ -- we expect in use connections to be the same once finished
          inUseConnections (+ 0)
        ]
      $ do
        holdPoolSlots
          appState
          ( \holdSlot releaseSlots -> do
              -- make sure waiting thread is signaled
              (`finally` releaseSlots)
                $
                -- expecting one more connection in use
                checkState'
                  metrics
                  [ inUseConnections (+ 1)
                  ]
                $ do
                  -- start a thread hanging on a single connection until signaled
                  holdSlot
                  -- main thread waits for ConnectionObservation with InUseConnectionStatus
                  -- after which used connections count should be incremented
                  waitFor (1 * sec) "InUseConnectionStatus" $ \x -> [o | o@(HasqlPoolObs (SQL.ConnectionObservation _ SQL.InUseConnectionStatus)) <- pure x]

              -- hanging thread was signaled and should return the connection
              waitFor (1 * sec) "ReadyForUseConnectionStatus" $ \x -> [o | o@(HasqlPoolObs (SQL.ConnectionObservation _ (SQL.ReadyForUseConnectionStatus _))) <- pure x]
          )
  it "Should track in use connections correctly after session exception" $ do
    SpecState{specAppState = appState, specMetrics = MetricsState{poolMetrics = metrics}, specObsChan} <- getState
    let waitFor = waitForObs specObsChan

    liftIO
      $ checkState'
        metrics
        [ -- we expect in use connections to be the same once finished
          inUseConnections (+ 0)
        ]
      $ do
        void $ forkIO $ void $ try @SomeException $ AppState.usePool appState $ throwIO TestError
        waitFor (1 * sec) "InUseConnectionStatus" $ \x -> [o | o@(HasqlPoolObs (SQL.ConnectionObservation _ (SQL.TerminatedConnectionStatus _))) <- pure x]
  where
    holdPoolSlots appState act = do
      signal <- newEmptyMVar
      let
        holdSlot = hold appState signal
        releaseSlots = putMVar signal ()
      act holdSlot releaseSlots
    hold appState signal = void $ forkIO $ void $ AppState.usePool appState $ liftIO $ readMVar signal
    -- prometheus-client api to handle vectors is convoluted
    schemaCacheLoads label =
      expectField @"schemaCacheLoads" $
        fmap (maybe (0 :: Int) round . lookup label) . (`getVectorWith` getCounter)
    inUseConnections = expectField @"connTrack" ((inUse <$>) . connectionCounts)
    sec = 1000000

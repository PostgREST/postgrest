{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MonadComprehensions #-}
{-# LANGUAGE NamedFieldPuns #-}

module Observation.PoolSpec where

import Network.Wai (Application)
import Protolude
import Test.Hspec (SpecWith, describe, it)
import Test.Hspec.Wai (getState)

import ObsHelper
import PostgREST.Config (AppConfig (configDbPoolAcquisitionTimeout, configDbPoolSize))
import PostgREST.Metrics (MetricsState (..))
import PostgREST.Metrics.Pool (ConnStats (..), PoolMetrics (..), connectionCounts)
import PostgREST.Metrics.Types (MetricsModule (MetricsModule, moduleSamples))
import PostgREST.Observation

import Hasql.Pool.Observation qualified as SQL
import PostgREST.AppState qualified as AppState

data TestError = TestError deriving (Eq, Show)

instance Exception TestError

spec :: SpecWith (SpecState, Application)
spec = describe "Server started with metrics enabled" $ do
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
        holdSlot = void $ forkIO $ void $ AppState.usePool appState $ liftIO $ readMVar signal
        releaseSlots = putMVar signal ()
      act holdSlot releaseSlots
    inUseConnections = expectField @"connTrack" ((inUse <$>) . connectionCounts)
    sec = 1000000

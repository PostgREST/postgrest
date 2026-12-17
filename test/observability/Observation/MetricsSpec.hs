module Observation.MetricsSpec where

import Network.Wai (Application)
import Prometheus (Info (..), SampleGroup (..))
import Protolude
import Test.Hspec (SpecWith, describe, it, shouldBe)
import Test.Hspec.Wai (getState)

import ObsHelper

import PostgREST.AppState qualified as AppState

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
                     "pgrst_jwt_cache_evictions_total",
                     "pgrst_jwt_cache_thrashing_total"
                   ]

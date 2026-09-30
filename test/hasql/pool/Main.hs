module Main where

import Control.Concurrent.STM
import Data.Functor.Contravariant (contramap)
import Data.Time (DiffTime, diffUTCTime, getCurrentTime)
import Protolude
import Test.Hspec

import Data.Text qualified as Text
import System.Random.Stateful qualified as Random

import Hasql.Pool
import Hasql.Pool.Observation (ConnectionStatus (ConnectingConnectionStatus, TerminatedConnectionStatus), ConnectionTerminationReason (..), Observation (ConnectionObservation))

import Hasql.Connection qualified as Connection
import Hasql.Connection.Setting qualified as Connection.Setting
import Hasql.Decoders qualified as Decoders
import Hasql.Encoders qualified as Encoders
import Hasql.Pool.Config qualified as Config
import Hasql.Session qualified as Session
import Hasql.Statement qualified as Statement

-- | The settings of a pool under test
data PoolSettings = PoolSettings
  { poolSize :: Int,
    acquisitionTimeout :: DiffTime,
    maxLifetime :: DiffTime,
    maxIdletime :: DiffTime,
    observer :: Observation -> IO ()
  }

defaultPoolSettings :: PoolSettings
defaultPoolSettings =
  PoolSettings
    { poolSize = 3,
      acquisitionTimeout = 10,
      maxLifetime = 1_800,
      maxIdletime = 1_800,
      observer = \_ -> pure ()
    }

data TestError = TestError deriving (Eq, Show)

instance Exception TestError

main :: IO ()
main = do
  -- for test cases where we want to read observations
  observations <- newTQueueIO
  -- libpq reads the connection parameters from the PG* variables
  let
    connectionString = ""
    withPool PoolSettings{poolSize, acquisitionTimeout, maxLifetime, maxIdletime, observer} connString =
      bracket
        ( do
            void $ atomically $ flushTQueue observations
            acquire
              ( Config.settings
                  [ Config.size poolSize,
                    Config.acquisitionTimeout acquisitionTimeout,
                    Config.agingTimeout maxLifetime,
                    Config.idlenessTimeout maxIdletime,
                    Config.observationHandler observer,
                    Config.staticConnectionSettings
                      [ Connection.Setting.connection
                          connString
                      ]
                  ]
              )
        )
        release
    withDefaultPool =
      withPool defaultPoolSettings connectionString
    addToQueue = atomically . writeTQueue observations

  hspec . describe "" $ do
    it "Releases a spot in the pool when there is a query error" $ withDefaultPool $ \pool -> do
      use pool badQuerySession `shouldNotReturn` Right ()
      use pool selectOneSession `shouldReturn` Right 1
    it "Simulation of connection error works" $ withDefaultPool $ \pool -> do
      res <- use pool $ closeConnSession >> selectOneSession
      shouldSatisfy res $ \case
        Left (SessionUsageError (Session.QueryError _ _ (Session.ClientError _))) -> True
        _ -> False
    it "Connection errors cause eviction of connection" $ withDefaultPool $ \pool -> do
      _ <- use pool $ closeConnSession >> selectOneSession
      _ <- use pool $ closeConnSession >> selectOneSession
      _ <- use pool $ closeConnSession >> selectOneSession
      res <- use pool selectOneSession
      shouldSatisfy res isRight
    it "Connection gets returned to the pool after normal use" $ withDefaultPool $ \pool -> do
      _ <- use pool selectOneSession
      _ <- use pool selectOneSession
      _ <- use pool selectOneSession
      _ <- use pool selectOneSession
      res <- use pool selectOneSession
      shouldSatisfy res isRight
    it "Connection gets returned to the pool after non-connection error" $ withDefaultPool $ \pool -> do
      _ <- use pool badQuerySession
      _ <- use pool badQuerySession
      _ <- use pool badQuerySession
      _ <- use pool badQuerySession
      res <- use pool selectOneSession
      shouldSatisfy res isRight
    it "The pool remains usable after release" $ withDefaultPool $ \pool -> do
      _ <- use pool selectOneSession
      release pool
      res <- use pool selectOneSession
      shouldSatisfy res isRight
    it "Getting and setting session variables works" $ withDefaultPool $ \pool -> do
      res <- use pool $ getSettingSession "testing.foo"
      res `shouldBe` Right Nothing
      res2 <- use pool $ do
        setSettingSession "testing.foo" "hello world"
        getSettingSession "testing.foo"
      res2 `shouldBe` Right (Just "hello world")
    it "Session variables stay set when a connection gets reused" $ withPool defaultPoolSettings{poolSize = 1} connectionString $ \pool -> do
      res <- use pool $ setSettingSession "testing.foo" "hello world"
      res `shouldBe` Right ()
      res2 <- use pool $ getSettingSession "testing.foo"
      res2 `shouldBe` Right (Just "hello world")
    it "Releasing the pool resets session variables" $ withPool defaultPoolSettings{poolSize = 1} connectionString $ \pool -> do
      res <- use pool $ setSettingSession "testing.foo" "hello world"
      res `shouldBe` Right ()
      release pool
      res2 <- use pool $ getSettingSession "testing.foo"
      res2 `shouldBe` Right Nothing
    it "Times out connection acquisition" $
      -- 1ms timeout
      -- 1ms timeout
      -- 1ms timeout
      withPool defaultPoolSettings{poolSize = 1, acquisitionTimeout = 0.001} connectionString $
        \pool -> do
          sleeping <- newEmptyMVar
          t0 <- getCurrentTime
          res <-
            race
              ( use pool $
                  liftIO $
                    do
                      putMVar sleeping ()
                      threadDelay 1_000_000 -- 1s
              )
              ( do
                  takeMVar sleeping
                  use pool selectOneSession
              )
          t1 <- getCurrentTime
          res `shouldBe` Right (Left AcquisitionTimeoutUsageError)
          diffUTCTime t1 t0 `shouldSatisfy` (< 0.5) -- 0.5s
    it "Passively times out old connections (maxLifetime)" $
      -- 0.5s connection lifetime
      -- 0.5s connection lifetime
      -- 0.5s connection lifetime
      withPool defaultPoolSettings{poolSize = 1, maxLifetime = 0.5} connectionString $
        \pool -> do
          res <- use pool $ setSettingSession "testing.foo" "hello world"
          res `shouldBe` Right ()
          res2 <- use pool $ getSettingSession "testing.foo"
          res2 `shouldBe` Right (Just "hello world")
          threadDelay 1_000_000 -- 1s
          res3 <- use pool $ getSettingSession "testing.foo"
          res3 `shouldBe` Right Nothing
    it "Counts active connections" $ do
      (taggedConnectionSettings, appName) <- tagConnection connectionString
      withPool defaultPoolSettings taggedConnectionSettings $ \pool -> do
        res <- use pool $ countConnectionsSession appName
        res `shouldBe` Right 1

    it "Actively times out old connections (maxLifetime)" $ do
      withDefaultPool $ \countPool -> do
        (taggedConnectionSettings, appName) <- tagConnection connectionString
        withPool defaultPoolSettings{maxLifetime = 0.5} taggedConnectionSettings $ \limitedPool -> do
          res <- use limitedPool selectOneSession
          res `shouldBe` Right 1
          res2 <- use countPool $ countConnectionsSession appName
          res2 `shouldBe` Right 1
          threadDelay 1_000_000 -- 1s
          res3 <- use countPool $ countConnectionsSession appName
          res3 `shouldBe` Right 0
    it "Actively times out idle connections (maxIdletime)" $ do
      withDefaultPool $ \countPool -> do
        (taggedConnectionSettings, appName) <- tagConnection connectionString
        -- the lifetime is much longer, so only the idle timeout can terminate the connection
        withPool defaultPoolSettings{maxIdletime = 0.5} taggedConnectionSettings $ \limitedPool -> do
          res <- use limitedPool selectOneSession
          res `shouldBe` Right 1
          res2 <- use countPool $ countConnectionsSession appName
          res2 `shouldBe` Right 1
          threadDelay 1_500_000 -- 1.5s
          res3 <- use countPool $ countConnectionsSession appName
          res3 `shouldBe` Right 0
    it "Reuses the most recently used connection so that the others become idle (maxIdletime)" $ do
      withDefaultPool $ \countPool -> do
        (taggedConnectionSettings, appName) <- tagConnection connectionString
        withPool defaultPoolSettings{maxIdletime = 0.5} taggedConnectionSettings $ \limitedPool -> do
          -- open all the connections of the pool, keeping them in use for 0.1s
          runConcurrently . for_ [1 :: Int .. 3] $ \_ ->
            Concurrently . use limitedPool $ liftIO $ threadDelay 100_000
          -- a connection that is returned to the pool is used again before the others,
          -- which are not used for longer than the idle time, so they time out
          forM_ [1 :: Int .. 15] $ \_ -> do
            res <- use limitedPool selectOneSession
            res `shouldBe` Right 1
            threadDelay 100_000 -- 0.1s
          res2 <- use countPool $ countConnectionsSession appName
          res2 `shouldBe` Right 1
    it "Times out old connections (maxIdletime)" $ do
      -- 0.5s connection idle time
      withPool defaultPoolSettings{poolSize = 1, maxIdletime = 0.5} connectionString $ \pool -> do
        res <- use pool $ setSettingSession "testing.foo" "hello world"
        res `shouldBe` Right ()
        res2 <- use pool $ getSettingSession "testing.foo"
        res2 `shouldBe` Right (Just "hello world")
        -- busy sleep, to keep connection alive
        forM_ [1 :: Int .. 10] $ \_ -> do
          r <- use pool selectOneSession
          r `shouldBe` Right 1
          threadDelay 100_000 -- 0.1s
        res3 <- use pool $ getSettingSession "testing.foo"
        res3 `shouldBe` Right (Just "hello world")
        -- idle sleep, connection times out
        threadDelay 1_000_000 -- 1s
        res4 <- use pool $ getSettingSession "testing.foo"
        res4 `shouldBe` Right Nothing
    it "Should rethrow user supplied exception" $ withPool defaultPoolSettings connectionString $ \pool -> do
      use pool (throwIO TestError) `shouldThrow` (== TestError)
    it "Should observe a SessionExceptionTerminationReason on user supplied exception" $ withPool defaultPoolSettings{observer = addToQueue} connectionString $ \pool -> do
      void $ try @SomeException $ use pool (throwIO TestError)
      observationsList <- atomically $ flushTQueue observations
      let matchTestError =
            ( \case
                (ConnectionObservation _ (TerminatedConnectionStatus (SessionExceptionTerminationReason ex))) -> fromException ex == Just TestError
                _ -> False
            )
      observationsList `shouldSatisfy` any matchTestError
    it "Should discard connection on user supplied exception instead of reusing" $ withPool defaultPoolSettings{poolSize = 1, observer = addToQueue} connectionString $ \pool -> do
      void $ try @SomeException $ use pool (throwIO TestError)
      void $ use pool $ pure ()
      observationsList <- atomically $ flushTQueue observations
      let
        matchNewConnectionObservation =
          ( \case
              (ConnectionObservation _ ConnectingConnectionStatus) -> True
              _ -> False
          )
        opensTwoConnections l = length (filter matchNewConnectionObservation l) == 2
      observationsList `shouldSatisfy` opensTwoConnections
    it "Replaces idle connections the server closed" $
      withPool defaultPoolSettings{poolSize = 1} (connectionString <> " user=postgres") $ \admin -> do
        (taggedConnectionSettings, appName) <- tagConnection connectionString
        withPool defaultPoolSettings{poolSize = 2} taggedConnectionSettings $ \pool -> do
          use pool selectOneSession `shouldReturn` Right 1
          -- the server closes the idle connection, as when it shuts down
          use admin (terminateSession appName) `shouldReturn` Right 1
          threadDelay 100_000 -- 0.1s
          use pool selectOneSession `shouldReturn` Right 1
    it "Doesn't keep connections a server error left broken" $
      withPool defaultPoolSettings{poolSize = 1} (connectionString <> " user=postgres") $ \admin -> do
        (taggedConnectionSettings, appName) <- tagConnection connectionString
        seen <- newMVar []
        let config =
              Config.settings
                [ Config.size 1,
                  Config.staticConnectionSettings [Connection.Setting.connection taggedConnectionSettings],
                  Config.observationHandler $ \observation -> modifyMVar_ seen (pure . (observation :))
                ]
        bracket (acquire config) release $ \pool -> do
          withAsync (use pool $ Session.sql "SELECT pg_sleep(2)") $ \sleeper -> do
            threadDelay 300_000 -- 0.3s
            -- the server terminates the connection during the session
            use admin (terminateSession appName) `shouldReturn` Right 1
            wait sleeper >>= (`shouldSatisfy` isLeft)
          -- the connection is closed instead of returned to the pool
          latest <- take 1 <$> readMVar seen
          latest `shouldSatisfy` \case
            [ConnectionObservation _ (TerminatedConnectionStatus _)] -> True
            _ -> False
          use pool selectOneSession `shouldReturn` Right 1

tagConnection :: Text -> IO (Text, Text)
tagConnection connectionString = do
  tag <- Random.uniformWord32 Random.globalStdGen
  let appName = "hasql-pool-test-" <> show tag
  return (connectionString <> " application_name=" <> Text.pack appName, Text.pack appName)

terminateSession :: Text -> Session.Session Int64
terminateSession appName = do
  Session.statement appName statement
  where
    statement = Statement.Statement "SELECT count(pg_terminate_backend(pid)) FROM pg_stat_activity WHERE application_name = $1" encoder decoder True
    encoder = Encoders.param (Encoders.nonNullable Encoders.text)
    decoder = Decoders.singleRow (Decoders.column (Decoders.nonNullable Decoders.int8))

selectOneSession :: Session.Session Int64
selectOneSession =
  Session.statement () statement
  where
    statement = Statement.Statement "SELECT 1" Encoders.noParams decoder True
    decoder = Decoders.singleRow (Decoders.column (Decoders.nonNullable Decoders.int8))

badQuerySession :: Session.Session ()
badQuerySession =
  Session.statement () statement
  where
    statement = Statement.Statement "zzz" Encoders.noParams Decoders.noResult True

closeConnSession :: Session.Session ()
closeConnSession = do
  conn <- ask
  liftIO $ Connection.release conn

setSettingSession :: Text -> Text -> Session.Session ()
setSettingSession name value = do
  Session.statement (name, value) statement
  where
    statement = Statement.Statement "SELECT set_config($1, $2, false)" encoder Decoders.noResult True
    encoder =
      contramap fst (Encoders.param (Encoders.nonNullable Encoders.text))
        <> contramap snd (Encoders.param (Encoders.nonNullable Encoders.text))

getSettingSession :: Text -> Session.Session (Maybe Text)
getSettingSession name = do
  Session.statement name statement
  where
    statement = Statement.Statement "SELECT current_setting($1, true)" encoder decoder True
    encoder = Encoders.param (Encoders.nonNullable Encoders.text)
    decoder = Decoders.singleRow (Decoders.column (Decoders.nullable Decoders.text))

countConnectionsSession :: Text -> Session.Session Int64
countConnectionsSession appName = do
  Session.statement appName statement
  where
    statement = Statement.Statement "SELECT count(*) FROM pg_stat_activity WHERE application_name = $1" encoder decoder True
    encoder = Encoders.param (Encoders.nonNullable Encoders.text)
    decoder = Decoders.singleRow (Decoders.column (Decoders.nonNullable Decoders.int8))

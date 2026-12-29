-- |
-- This module provides a low-level effectful API dealing with the connections to the database.
module Hasql.Connection.Core where

import Hasql.Prelude

import Hasql.Connection.Config qualified as Config
import Hasql.Connection.Setting qualified as Setting
import Hasql.LibPq14 qualified as LibPQ
import Hasql.PreparedStatementRegistry qualified as PreparedStatementRegistry

-- |
-- A single connection to the database.
data Connection
  = Connection
      !Bool
      -- ^ Whether prepared statements are allowed.
      !(MVar LibPQ.Connection)
      -- ^ Lower level libpq connection.
      !PreparedStatementRegistry.PreparedStatementRegistry
      -- ^ Prepared statement registry.

-- |
-- Possible details of the connection acquistion error.
type ConnectionError =
  Maybe ByteString

-- |
-- Establish a connection according to the provided settings.
acquire
  :: [Setting.Setting]
  -> IO (Either ConnectionError Connection)
acquire settings =
  {-# SCC "acquire" #-}
  runExceptT $ do
    pqConnection <- lift (LibPQ.connectdb (Config.connectionString config))
    lift (checkConnectionStatus pqConnection) >>= traverse_ throwError
    lift (initConnection pqConnection)
    registry <- lift PreparedStatementRegistry.new
    pqConnectionRef <- lift (newMVar pqConnection)
    pure (Connection (Config.usePreparedStatements config) pqConnectionRef registry)
  where
    config = Config.fromUpdates settings

-- |
-- Release the connection.
release :: Connection -> IO ()
release (Connection _ pqConnectionRef _) =
  mask_ $ do
    nullConnection <- LibPQ.newNullConnection
    pqConnection <- swapMVar pqConnectionRef nullConnection
    LibPQ.finish pqConnection

-- |
-- Execute an operation on the raw @libpq@ 'LibPQ.Connection'.
--
-- The access to the connection is exclusive.
withLibPQConnection :: Connection -> (LibPQ.Connection -> IO a) -> IO a
withLibPQConnection (Connection _ pqConnectionRef _) =
  withMVar pqConnectionRef

{-# INLINE checkConnectionStatus #-}
checkConnectionStatus :: LibPQ.Connection -> IO (Maybe (Maybe ByteString))
checkConnectionStatus c =
  do
    s <- LibPQ.status c
    case s of
      LibPQ.ConnectionOk -> return Nothing
      _ -> fmap Just (LibPQ.errorMessage c)

{-# INLINE initConnection #-}
initConnection :: LibPQ.Connection -> IO ()
initConnection c = do
  void $ LibPQ.disableNoticeReporting c
  void $ LibPQ.exec c "SET client_encoding = 'UTF8';"

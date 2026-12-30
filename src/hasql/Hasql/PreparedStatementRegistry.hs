module Hasql.PreparedStatementRegistry
  ( PreparedStatementRegistry
  , new
  , getPreparedStatementKey
  , reset
  )
where

import ByteString.StrictBuilder qualified as B
import Data.HashTable.IO qualified as HT

import Hasql.Errors (CommandError)
import Hasql.Prelude hiding (reset)

import Hasql.Decoders.Result qualified as Decoders.Result
import Hasql.Decoders.Results qualified as Decoders.Results
import Hasql.LibPq14 qualified as Pq

-- |
-- Local statement key.
data LocalKey
  = LocalKey !ByteString ![Pq.Oid]
  deriving (Eq, Show)

instance Hashable LocalKey where
  {-# INLINE hashWithSalt #-}
  hashWithSalt salt (LocalKey template _) =
    hashWithSalt salt template

data PreparedStatementRegistry
  = PreparedStatementRegistry
  { table :: !(HT.BasicHashTable LocalKey ByteString),
    counter :: !(IORef Word)
  }

{-# INLINEABLE new #-}
new :: IO PreparedStatementRegistry
new =
  PreparedStatementRegistry <$> HT.new <*> newIORef 0

{-# INLINE getPreparedStatementKey #-}
-- The main idea is to check if the key exists, otherwise create it.
getPreparedStatementKey
  :: Pq.Connection
  -> PreparedStatementRegistry
  -> ByteString
  -> [Pq.Oid]
  -> IO (Either CommandError ByteString)
getPreparedStatementKey connection PreparedStatementRegistry{..} template oidList =
  {-# SCC "getPreparedStatementKey" #-}
  HT.lookup table localKey >>= \case
    Just key -> pure (Right key)
    Nothing -> do
      n <- readIORef counter
      let key = B.builderBytes (B.asciiIntegral n)
      -- As documented on pg docs, PQsendPrepare just returns a confirmation of the dispatch of the async request,
      -- PQgetResult (which getResults uses underlyingly) still needs to run to check if the prepare was successful.
      -- https://www.postgresql.org/docs/17/libpq-async.html#LIBPQ-PQSENDPREPARE
      sent <- Pq.sendPrepare connection key template (if null oidList then Nothing else Just oidList)
      Decoders.Results.getResults connection (resultsDecoder sent) >>= \case
        Left err -> pure (Left err)
        Right () -> do
          HT.insert table localKey key
          writeIORef counter (succ n)
          pure (Right key)
  where
    localKey =
      LocalKey template oidList
    resultsDecoder sent =
      if sent then
        Decoders.Results.single Decoders.Result.noResult
      else
        Decoders.Results.clientError

reset :: PreparedStatementRegistry -> IO ()
reset (PreparedStatementRegistry table counter) = do
  -- TODO: This is a temporary measure.
  -- We should just move to a pure implementation.
  do
    entries <- HT.toList table
    forM_ entries \(k, _) -> HT.delete table k
  writeIORef counter 0

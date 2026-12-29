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
import Hasql.Prelude hiding (lookup, reset)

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

{-# INLINEABLE update #-}
update :: LocalKey -> (ByteString -> IO (Bool, a)) -> (ByteString -> IO a) -> PreparedStatementRegistry -> IO a
update localKey onNewRemoteKey onOldRemoteKey PreparedStatementRegistry{..} =
  lookup >>= maybe new' old
  where
    lookup =
      HT.lookup table localKey
    new' =
      readIORef counter >>= onN
      where
        onN n =
          do
            (save, result) <- onNewRemoteKey remoteKey
            when save $ do
              HT.insert table localKey remoteKey
              writeIORef counter (succ n)
            return result
          where
            remoteKey =
              B.builderBytes . B.asciiIntegral $ n
    old =
      onOldRemoteKey

{-# INLINE getPreparedStatementKey #-}
getPreparedStatementKey
  :: Pq.Connection
  -> PreparedStatementRegistry
  -> ByteString
  -> [Pq.Oid]
  -> IO (Either CommandError ByteString)
getPreparedStatementKey connection registry template oidList =
  {-# SCC "getPreparedStatementKey" #-}
  update localKey onNewRemoteKey onOldRemoteKey registry
  where
    localKey =
      LocalKey template oidList
    onNewRemoteKey key =
      do
        sent <- Pq.sendPrepare connection key template (mfilter (not . null) (Just oidList))
        resultsMapping <$> Decoders.Results.getResults connection (resultsDecoder sent)
      where
        resultsDecoder sent =
          if sent then
            Decoders.Results.single Decoders.Result.noResult
          else
            Decoders.Results.clientError
        resultsMapping =
          \case
            Left x -> (False, Left x)
            Right _ -> (True, Right key)
    onOldRemoteKey key =
      pure (pure key)

reset :: PreparedStatementRegistry -> IO ()
reset (PreparedStatementRegistry table counter) = do
  -- TODO: This is a temporary measure.
  -- We should just move to a pure implementation.
  do
    entries <- HT.toList table
    forM_ entries \(k, _) -> HT.delete table k
  writeIORef counter 0

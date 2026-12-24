-- |
-- An API of low-level IO operations.
module Hasql.IO where

import Hasql.Errors
import Hasql.Prelude

import Hasql.Decoders.Result qualified as ResultDecoders
import Hasql.Decoders.Results qualified as ResultsDecoders
import Hasql.Encoders.Params qualified as ParamsEncoders
import Hasql.LibPq14 qualified as LibPQ
import Hasql.PreparedStatementRegistry qualified as PreparedStatementRegistry

{-# INLINE acquireConnection #-}
acquireConnection :: ByteString -> IO LibPQ.Connection
acquireConnection =
  LibPQ.connectdb

{-# INLINE acquirePreparedStatementRegistry #-}
acquirePreparedStatementRegistry :: IO PreparedStatementRegistry.PreparedStatementRegistry
acquirePreparedStatementRegistry =
  PreparedStatementRegistry.new

{-# INLINE releaseConnection #-}
releaseConnection :: LibPQ.Connection -> IO ()
releaseConnection = LibPQ.finish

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

{-# INLINE getResults #-}
getResults :: LibPQ.Connection -> ResultsDecoders.Results a -> IO (Either CommandError a)
getResults connection decoder =
  {-# SCC "getResults" #-}
  (<*) <$> get <*> dropRemainders
  where
    get =
      ResultsDecoders.run decoder connection
    dropRemainders =
      ResultsDecoders.run ResultsDecoders.dropRemainders connection

{-# INLINE getPreparedStatementKey #-}
getPreparedStatementKey
  :: LibPQ.Connection
  -> PreparedStatementRegistry.PreparedStatementRegistry
  -> ByteString
  -> [LibPQ.Oid]
  -> IO (Either CommandError ByteString)
getPreparedStatementKey connection registry template oidList =
  {-# SCC "getPreparedStatementKey" #-}
  PreparedStatementRegistry.update localKey onNewRemoteKey onOldRemoteKey registry
  where
    localKey =
      PreparedStatementRegistry.LocalKey template oidList
    onNewRemoteKey key =
      do
        sent <- LibPQ.sendPrepare connection key template (mfilter (not . null) (Just oidList))
        resultsMapping <$> getResults connection (resultsDecoder sent)
      where
        resultsDecoder sent =
          if sent then
            ResultsDecoders.single ResultDecoders.noResult
          else
            ResultsDecoders.clientError
        resultsMapping =
          \case
            Left x -> (False, Left x)
            Right _ -> (True, Right key)
    onOldRemoteKey key =
      pure (pure key)

{-# INLINE checkedSend #-}
checkedSend :: LibPQ.Connection -> IO Bool -> IO (Either CommandError ())
checkedSend connection send =
  send >>= \case
    False -> Left . ClientError <$> LibPQ.errorMessage connection
    True -> pure (Right ())

{-# INLINE sendPreparedParametricStatement #-}
sendPreparedParametricStatement
  :: LibPQ.Connection
  -> PreparedStatementRegistry.PreparedStatementRegistry
  -> ByteString
  -> ParamsEncoders.Params a
  -> a
  -> IO (Either CommandError ())
sendPreparedParametricStatement connection registry template encoder input =
  runExceptT $ do
    key <- ExceptT $ getPreparedStatementKey connection registry template oidList
    ExceptT $ checkedSend connection $ LibPQ.sendQueryPrepared connection key valueAndFormatList LibPQ.Binary
  where
    (oidList, valueAndFormatList) =
      ParamsEncoders.compilePreparedStatementData encoder input

{-# INLINE sendUnpreparedParametricStatement #-}
sendUnpreparedParametricStatement
  :: LibPQ.Connection
  -> ByteString
  -> ParamsEncoders.Params a
  -> a
  -> IO (Either CommandError ())
sendUnpreparedParametricStatement connection template encoder input =
  checkedSend connection
    $ LibPQ.sendQueryParams
      connection
      template
      (ParamsEncoders.compileUnpreparedStatementData encoder input)
      LibPQ.Binary

{-# INLINE sendParametricStatement #-}
sendParametricStatement
  :: LibPQ.Connection
  -> PreparedStatementRegistry.PreparedStatementRegistry
  -> ByteString
  -> ParamsEncoders.Params a
  -> Bool
  -> a
  -> IO (Either CommandError ())
sendParametricStatement connection registry template encoder prepared params =
  {-# SCC "sendParametricStatement" #-}
  if prepared then
    sendPreparedParametricStatement connection registry template encoder params
  else
    sendUnpreparedParametricStatement connection template encoder params

{-# INLINE sendNonparametricStatement #-}
sendNonparametricStatement :: LibPQ.Connection -> ByteString -> IO (Either CommandError ())
sendNonparametricStatement connection sql =
  checkedSend connection $ LibPQ.sendQuery connection sql

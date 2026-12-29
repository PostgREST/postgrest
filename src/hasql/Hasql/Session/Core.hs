module Hasql.Session.Core where

import Hasql.Errors
import Hasql.Prelude

import Hasql.Connection.Core qualified as Connection
import Hasql.Decoders.All qualified as Decoders
import Hasql.Decoders.Result qualified as Decoders.Result
import Hasql.Decoders.Results qualified as Decoders.Results
import Hasql.Encoders.All qualified as Encoders
import Hasql.Encoders.Params qualified as Encoders.Params
import Hasql.LibPq14 qualified as Pq
import Hasql.PreparedStatementRegistry qualified as PreparedStatementRegistry
import Hasql.Statement qualified as Statement

-- |
-- A batch of actions to be executed in the context of a database connection.
newtype Session a
  = Session (ReaderT Connection.Connection (ExceptT SessionError IO) a)
  deriving (Applicative, Functor, Monad, MonadError SessionError, MonadIO, MonadReader Connection.Connection)

-- |
-- Executes a bunch of commands on the provided connection.
run :: Session a -> Connection.Connection -> IO (Either SessionError a)
run (Session impl) connection =
  mask $ \restore -> onException (restore main) handler
  where
    main =
      runExceptT $ runReaderT impl connection
    handler =
      case connection of
        Connection.Connection _ pqConnVar registry ->
          withMVar pqConnVar \pqConn ->
            Pq.transactionStatus pqConn >>= \case
              Pq.TransIdle -> pure ()
              _ -> do
                PreparedStatementRegistry.reset registry
                Pq.reset pqConn

-- |
-- Possibly a multi-statement query,
-- which however cannot be parameterized or prepared,
-- nor can any results of it be collected.
sql :: ByteString -> Session ()
sql sql' =
  Session
    $ ReaderT
    $ \(Connection.Connection _ pqConnectionRef _) ->
      ExceptT
        $ fmap (first (QueryError sql' []))
        $ withMVar pqConnectionRef
        $ \pqConnection -> do
          r1 <- sendNonparametricStatement pqConnection sql'
          r2 <- Decoders.Results.getResults pqConnection decoder
          return $ r1 *> r2
  where
    decoder =
      Decoders.Results.single Decoders.Result.noResult

-- |
-- Execute a statement by providing parameters to it.
statement :: params -> Statement.Statement params result -> Session result
statement input (Statement.Statement template (Encoders.Params paramsEncoder) (Decoders.Result decoder) preparable) =
  Session
    $ ReaderT
    $ \(Connection.Connection usePreparedStatements pqConnectionRef registry) ->
      ExceptT
        $ fmap (first (QueryError template (Encoders.Params.renderReadable paramsEncoder input)))
        $ withMVar pqConnectionRef
        $ \pqConnection -> do
          r1 <- sendParametricStatement pqConnection registry template paramsEncoder (usePreparedStatements && preparable) input
          r2 <- Decoders.Results.getResults pqConnection decoder
          return $ r1 *> r2

{-# INLINE checkedSend #-}
checkedSend :: Pq.Connection -> IO Bool -> IO (Either CommandError ())
checkedSend connection send =
  send >>= \case
    False -> Left . ClientError <$> Pq.errorMessage connection
    True -> pure (Right ())

{-# INLINE sendPreparedParametricStatement #-}
sendPreparedParametricStatement
  :: Pq.Connection
  -> PreparedStatementRegistry.PreparedStatementRegistry
  -> ByteString
  -> Encoders.Params.Params a
  -> a
  -> IO (Either CommandError ())
sendPreparedParametricStatement connection registry template encoder input =
  runExceptT $ do
    key <- ExceptT $ PreparedStatementRegistry.getPreparedStatementKey connection registry template oidList
    ExceptT $ checkedSend connection $ Pq.sendQueryPrepared connection key valueAndFormatList Pq.Binary
  where
    (oidList, valueAndFormatList) =
      Encoders.Params.compilePreparedStatementData encoder input

{-# INLINE sendUnpreparedParametricStatement #-}
sendUnpreparedParametricStatement
  :: Pq.Connection
  -> ByteString
  -> Encoders.Params.Params a
  -> a
  -> IO (Either CommandError ())
sendUnpreparedParametricStatement connection template encoder input =
  checkedSend connection
    $ Pq.sendQueryParams
      connection
      template
      (Encoders.Params.compileUnpreparedStatementData encoder input)
      Pq.Binary

{-# INLINE sendParametricStatement #-}
sendParametricStatement
  :: Pq.Connection
  -> PreparedStatementRegistry.PreparedStatementRegistry
  -> ByteString
  -> Encoders.Params.Params a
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
sendNonparametricStatement :: Pq.Connection -> ByteString -> IO (Either CommandError ())
sendNonparametricStatement connection query =
  checkedSend connection $ Pq.sendQuery connection query

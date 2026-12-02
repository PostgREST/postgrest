-- |
-- An API for retrieval of multiple results.
-- Can be used to handle:
--
-- * A single result,
--
-- * Individual results of a multi-statement query
-- with the help of "Applicative" and "Monad",
--
-- * Row-by-row fetching.
module Hasql.Decoders.Results where

import Hasql.Errors
import Hasql.Prelude hiding (loop, many, maybe)

import Hasql.Decoders.Result qualified as Result
import Hasql.LibPq14 qualified as LibPQ
import Hasql.Prelude qualified as Prelude

newtype Results a
  = Results (ReaderT (Bool, LibPQ.Connection) (ExceptT CommandError IO) a)
  deriving (Applicative, Functor)

{-# INLINE run #-}
run :: Results a -> LibPQ.Connection -> Bool -> IO (Either CommandError a)
run (Results stack) conn idt =
  runExceptT (runReaderT stack (idt, conn))

{-# INLINE clientError #-}
clientError :: Results a
clientError =
  Results
    $ ReaderT
    $ \(_, connection) ->
      ExceptT
        $ fmap (Left . ClientError) (LibPQ.errorMessage connection)

-- |
-- A server always sends a SQLSTATE with an error. A failed result without one
-- was made up by libpq, which does so when the connection is lost mid-query
-- (\"server closed the connection unexpectedly\"). That is a client error:
-- the connection is unusable, not the statement wrong.
{-# INLINE fromResultError #-}
fromResultError :: ResultError -> CommandError
fromResultError = \case
  ServerError "" message _ _ -> ClientError (Just message)
  err -> ResultError err

-- |
-- Parse a single result.
{-# INLINE single #-}
single :: Result.Result a -> Results a
single resultDec =
  Results
    $ ReaderT
    $ \(integerDatetimes, connection) -> ExceptT $ do
      resultMaybe <- LibPQ.getResult connection
      case resultMaybe of
        Just result ->
          first fromResultError <$> Result.run resultDec integerDatetimes result
        Nothing ->
          fmap (Left . ClientError) (LibPQ.errorMessage connection)

{-# INLINE dropRemainders #-}
dropRemainders :: Results ()
dropRemainders =
  {-# SCC "dropRemainders" #-}
  Results $ ReaderT $ uncurry loop
  where
    loop integerDatetimes connection =
      getResultMaybe >>= Prelude.maybe (pure ()) onResult
      where
        getResultMaybe =
          lift $ LibPQ.getResult connection
        onResult result =
          loop integerDatetimes connection <* checkErrors
          where
            checkErrors =
              ExceptT (first fromResultError <$> Result.run Result.noResult integerDatetimes result)

-- |
-- Run a decoder, consume what is left, and settle the outcome with the state
-- of the connection.
--
-- A lost connection is decided by the connection status alone, whatever the
-- results contained, because what libpq reports about a dead connection varies:
-- when the socket closes silently libpq makes up a fatal result without a
-- SQLSTATE, and when the server announces its termination (57P01, 57P02) the
-- genuine fatal result comes first and the connection turns bad only when the
-- close that follows is read. Either way the statement failed because the
-- connection died, so the outcome is a 'ClientError': a pool then discards the
-- connection instead of handing it out again. A statement that succeeded stays
-- successful.
{-# INLINE runAndDrain #-}
runAndDrain :: Results a -> LibPQ.Connection -> Bool -> IO (Either CommandError a)
runAndDrain decoder connection integerDatetimes = do
  got <- run decoder connection integerDatetimes
  dropped <- run dropRemainders connection integerDatetimes
  -- Reads what the server sent meanwhile without waiting: libpq learns of the
  -- close only by reading it.
  _ <- LibPQ.consumeInput connection
  status <- LibPQ.status connection
  case (status, got) of
    (LibPQ.ConnectionBad, Left earlier) -> do
      details <- LibPQ.errorMessage connection
      pure (Left (ClientError (present details <|> explanation earlier)))
    (LibPQ.ConnectionBad, Right _) -> pure got
    _ -> pure (got <* dropped)
  where
    present :: Maybe ByteString -> Maybe ByteString
    present = \case
      Just bytes | bytes /= mempty -> Just bytes
      _ -> Nothing
    explanation = \case
      ClientError details -> details
      ResultError (ServerError code message _ _) -> Just (message <> " (SQLSTATE " <> code <> ")")
      _ -> Nothing

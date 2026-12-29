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
  = Results (ReaderT LibPQ.Connection (ExceptT CommandError IO) a)
  deriving (Applicative, Functor)

{-# INLINE run #-}
run :: Results a -> LibPQ.Connection -> IO (Either CommandError a)
run (Results stack) conn =
  runExceptT (runReaderT stack conn)

{-# INLINE clientError #-}
clientError :: Results a
clientError =
  Results
    $ ReaderT
    $ \connection ->
      ExceptT
        $ fmap (Left . ClientError) (LibPQ.errorMessage connection)

-- |
-- Parse a single result.
{-# INLINE single #-}
single :: Result.Result a -> Results a
single resultDec =
  Results
    $ ReaderT
    $ \connection -> ExceptT $ do
      resultMaybe <- LibPQ.getResult connection
      case resultMaybe of
        Just result ->
          first ResultError <$> Result.run resultDec result
        Nothing ->
          fmap (Left . ClientError) (LibPQ.errorMessage connection)

{-# INLINE dropRemainders #-}
dropRemainders :: Results ()
dropRemainders =
  {-# SCC "dropRemainders" #-}
  Results $ ReaderT loop
  where
    loop connection =
      getResultMaybe >>= Prelude.maybe (pure ()) onResult
      where
        getResultMaybe =
          lift $ LibPQ.getResult connection
        onResult result =
          loop connection <* checkErrors
          where
            checkErrors =
              ExceptT (first ResultError <$> Result.run Result.noResult result)

{-# INLINE getResults #-}
getResults :: LibPQ.Connection -> Results a -> IO (Either CommandError a)
getResults connection decoder =
  {-# SCC "getResults" #-}
  (<*) <$> get <*> remaining
  where
    get =
      run decoder connection
    remaining =
      run dropRemainders connection

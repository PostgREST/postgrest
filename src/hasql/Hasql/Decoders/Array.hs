module Hasql.Decoders.Array where

import PostgreSQL.Binary.Decoding qualified as A

import Hasql.Prelude hiding (replicateM)

newtype Array a
  = Array (A.Array a)
  deriving (Functor)

{-# INLINE run #-}
run :: Array a -> A.Value a
run (Array imp) =
  A.array imp

{-# INLINE dimension #-}
dimension :: (forall m. (Monad m) => Int -> m a -> m b) -> Array a -> Array b
dimension replicateM (Array imp) =
  Array $ A.dimensionArray replicateM imp

{-# INLINE value #-}
value :: A.Value a -> Array (Maybe a)
value decoder' =
  Array $ A.nullableValueArray decoder'

{-# INLINE nonNullValue #-}
nonNullValue :: A.Value a -> Array a
nonNullValue decoder' =
  Array $ A.valueArray decoder'

module Hasql.Decoders.Composite where

import PostgreSQL.Binary.Decoding qualified as A

import Hasql.Prelude

newtype Composite a
  = Composite (A.Composite a)
  deriving (Applicative, Functor)

{-# INLINE run #-}
run :: Composite a -> A.Value a
run (Composite imp) =
  A.composite imp

{-# INLINE value #-}
value :: A.Value a -> Composite (Maybe a)
value decoder' =
  Composite $ A.nullableValueComposite decoder'

{-# INLINE nonNullValue #-}
nonNullValue :: A.Value a -> Composite a
nonNullValue decoder' =
  Composite $ A.valueComposite decoder'

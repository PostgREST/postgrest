module Hasql.Encoders.Array where

import PostgreSQL.Binary.Encoding qualified as A
import TextBuilder qualified as C

import Hasql.Prelude hiding (fold)

import Hasql.PostgresTypeInfo qualified as B

data Array a
  = Array B.OID B.OID (a -> A.Array) (a -> C.TextBuilder)

{-# INLINE value #-}
value :: B.OID -> B.OID -> (a -> A.Encoding) -> (a -> C.TextBuilder) -> Array a
value valueOID arrayOID encoder =
  Array valueOID arrayOID (A.encodingArray . encoder)

{-# INLINE nullableValue #-}
nullableValue :: B.OID -> B.OID -> (a -> A.Encoding) -> (a -> C.TextBuilder) -> Array (Maybe a)
nullableValue valueOID arrayOID encoder renderer =
  let
    maybeEncoder =
      maybe A.nullArray (A.encodingArray . encoder)
    maybeRenderer =
      maybe (C.string "null") renderer
  in
    Array valueOID arrayOID maybeEncoder maybeRenderer

{-# INLINE dimension #-}
dimension :: (forall a. (a -> b -> a) -> a -> c -> a) -> Array b -> Array c
dimension fold (Array valueOID arrayOID elEncoder elRenderer) =
  let
    encoder =
      A.dimensionArray fold elEncoder
    renderer els =
      let folded =
            let step builder el =
                  if C.isEmpty builder then
                    C.char '[' <> elRenderer el
                  else
                    builder <> C.string ", " <> elRenderer el
            in  fold step mempty els
      in  if C.isEmpty folded then
            C.string "[]"
          else
            folded <> C.char ']'
  in
    Array valueOID arrayOID encoder renderer

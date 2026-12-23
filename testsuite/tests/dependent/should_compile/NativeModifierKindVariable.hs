{-# LANGUAGE Modifiers, DataKinds, PolyKinds #-}

-- Proposal #370, item 11 rejects a modifier of polymorphic kind. The kind
-- k -> Type of f only mentions the kind variable k of the declaration, so
-- %f is not polymorphic. GHC does not recognise it on an arrow, so it gives
-- the unrecognised-modifier warning and no error, with and without a
-- standalone kind signature.
module NativeModifierKindVariable where

import Data.Kind (Type)

type T :: (k -> Type) -> Type
data T f = MkT (Int %f -> Bool)

data U (f :: k -> Type) = MkU (Int %f -> Bool)

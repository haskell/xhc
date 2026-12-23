{-# LANGUAGE DependentTypes, GADTs, OverloadedRecordDot #-}

-- The kind of a datatype quantifies over a matchability, and a constructor
-- has a retained existential. The index of the result type keeps the
-- matchability of the constructor signature.
module RetainedConMatchabilityKind where

import Data.Kind (Type)
import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:))
import GHC.Matchability (Matchability)

type Retained :: forall {a :: Type} {m :: Matchability}. (a %m -> a %m -> a) -> Type
data Retained op where
  MkRetained ::
    forall (a :: Type) {m :: Matchability} (op :: a %m -> a %m -> a).
    foreach (i :: a) -> (i :~: i) -> Retained op

-- A match on the constructor.
unRetained :: forall {a :: Type} {m :: Matchability} (op :: a %m -> a %m -> a). Retained op -> ()
unRetained (MkRetained _ _) = ()

-- No kind signature: GHC infers the kind of the datatype.
data RetainedN op where
  MkRetainedN ::
    forall (a :: Type) {m :: Matchability} (op :: a %m -> a %m -> a).
    foreach (i :: a) -> (i :~: i) -> RetainedN op

-- The carrier is a visible binder of the kind.
type RetainedV :: forall (a :: Type) -> forall {m :: Matchability}. (a %m -> a %m -> a) -> Type
data RetainedV a op where
  MkRetainedV ::
    forall (a :: Type) {m :: Matchability} (op :: a %m -> a %m -> a).
    foreach (i :: a) -> (i :~: i) -> RetainedV a op

-- A specified matchability that the result type does not apply.
type RetainedS :: forall (m :: Matchability). (Bool %m -> Bool) -> Type
data RetainedS op where
  MkRetainedS ::
    forall (m :: Matchability) (op :: Bool %m -> Bool).
    foreach (i :: Bool) -> (i :~: i) -> RetainedS op

-- An arrow under a type constructor.
type RetainedP :: forall {m :: Matchability}. Proxy (Bool %m -> Bool) -> Type
data RetainedP op where
  MkRetainedP ::
    forall {m :: Matchability} (op :: Proxy (Bool %m -> Bool)).
    foreach (i :: Bool) -> (i :~: i) -> RetainedP op

-- A retained record whose parameter kind has an arrow under a type
-- constructor.
data Len (b :: Bool) where
  LenF :: Len 'False
  LenT :: Len 'True

type RetainedR :: forall {m :: Matchability}. Proxy (Bool %m -> Bool) -> Type
data RetainedR op = MkRetainedR { rLen :: Bool, rWit :: Len rLen, rP :: RetainedP op }

unRetainedR :: forall {m :: Matchability} (op :: Proxy (Bool %m -> Bool)). RetainedR op -> Bool
unRetainedR r = r.rLen

-- Infer the same parameter kind through the fields of an unsigned retained record.
data RetainedRN op = MkRetainedRN { rnLen :: Bool, rnWit :: Len rnLen, rnP :: RetainedP op }

unRetainedRN :: forall {m :: Matchability} (op :: Proxy (Bool %m -> Bool)). RetainedRN op -> Bool
unRetainedRN r = r.rnLen

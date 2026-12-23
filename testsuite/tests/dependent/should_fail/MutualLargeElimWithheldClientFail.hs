{-# LANGUAGE DataKinds, DependentTypes, GADTs, ScopedTypeVariables, TypeOperators #-}
module MutualLargeElimWithheldClientFail where

import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:)(Refl))
import qualified MutualLargeElimProv as P
import qualified MutualLargeElimUnexportedPeerProv as U

-- oddWithheld is exported without equations, so it must stay opaque.
badWithheld :: P.oddWithheld P.Z :~: Bool
badWithheld = Refl

badWithheldStep :: forall (n :: P.Nat). Proxy n -> P.evenWithheld (P.S (P.S n)) :~: Maybe (Either Int (P.evenWithheld n))
badWithheldStep _ = Refl

-- Rigid strict field must stay stuck so runtime demand matches type reduction.
badRigidStrict :: forall (b :: Bool) (n :: P.TagNat). Proxy b -> Proxy n -> P.evenTag (P.TS b n) :~: Maybe (P.oddTag n)
badRigidStrict _ _ = Refl

-- evenPub calls unexported oddPriv, so evenPub must not publish equations.
badUnexportedPeer :: U.evenPub U.Z :~: Int
badUnexportedPeer = Refl

{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
module TwoIndexGadtForeach where

import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import TwoIndexGadtForeachDefs

clientThinProof :: forall {m :: Nat} {n :: Nat}. foreach (t :: Thin m n) -> idOnThin t :~: t
clientThinProof TNil = Refl
clientThinProof (TKeep _) = Refl
clientThinProof (TDrop _) = Refl

clientRelProof :: forall {a :: Nat} {b :: Nat} {c :: Nat}. foreach (r :: Rel a b c) -> idRel r :~: r
clientRelProof RDiag = Refl
clientRelProof (RStep _) = Refl

unboxThin :: ThinBox m n -> Bool
unboxThin (MkThinBox t _) = case clientThinProof t of
    Refl -> okDrop t

sampleBox :: ThinBox (Succ Zero) (Succ Zero)
sampleBox = MkThinBox (TKeep TNil) Proxy

sampleChecks :: (idOnThin TNil :~: TNil, idRel (RDiag :: Rel Zero Zero Zero) :~: RDiag)
sampleChecks = (thinProof TNil, relProof RDiag)

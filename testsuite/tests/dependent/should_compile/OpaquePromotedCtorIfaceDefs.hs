{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE StandaloneKindSignatures #-}
module OpaquePromotedCtorIfaceDefs (
    BothWeak (..), StructRule (..), SeqProof (..), ProofEquiv (..), criticalPair,
) where

import Data.Kind (Type)
import GHC.Matchability (U)

data StructRule = SRWeak

type BothWeak ::
    forall {mode :: Type}.
    (StructRule -> mode -> Type) -> (mode %U -> mode) -> mode -> Type
data BothWeak hasRule dual m where
    MkBothWeak :: hasRule SRWeak m -> hasRule SRWeak (dual m) -> BothWeak hasRule dual m

type SeqProof ::
    forall {mode :: Type}.
    (StructRule -> mode -> Type) ->
    (mode %U -> mode) ->
    mode ->
    Type ->
    Type
data SeqProof hasRule dual m a where
    SPAxiom :: a -> SeqProof hasRule dual m a
#if defined(WRITTEN_ORDER)
    SPWeakenR ::
        forall {mode :: Type} (hasRule :: StructRule -> mode -> Type)
               (dual :: mode %U -> mode) (m :: mode) a.
        hasRule SRWeak m -> SeqProof hasRule dual m a -> SeqProof hasRule dual m a
#else
    SPWeakenR :: hasRule SRWeak m -> SeqProof hasRule dual m a -> SeqProof hasRule dual m a
#endif
    SPWeakenL :: hasRule SRWeak (dual m) -> SeqProof hasRule dual m a -> SeqProof hasRule dual m a
    SPCut :: SeqProof hasRule dual m a -> SeqProof hasRule dual m a -> SeqProof hasRule dual m a
type CutStep ::
    forall {mode :: Type} {hasRule :: StructRule -> mode -> Type} {dual :: mode %U -> mode} {m :: mode} {a :: Type}.
    SeqProof hasRule dual m a ->
    SeqProof hasRule dual m a ->
    Type
data CutStep d1 d2 where
    CSCutWeakenR ::
        forall {mode :: Type} {hasRule :: StructRule -> mode -> Type} {dual :: mode %U -> mode} {m :: mode} {a :: Type} {w :: hasRule SRWeak m} {d1 :: SeqProof hasRule dual m a} {d2 :: SeqProof hasRule dual m a}.
        CutStep (SPCut (SPWeakenR w d1) d2) d1
    CSCutWeakenL ::
        forall {mode :: Type} {hasRule :: StructRule -> mode -> Type} {dual :: mode %U -> mode} {m :: mode} {a :: Type} {w :: hasRule SRWeak (dual m)} {d1 :: SeqProof hasRule dual m a} {d2 :: SeqProof hasRule dual m a}.
        CutStep (SPCut d1 (SPWeakenL w d2)) d2
type ProofEquiv ::
    forall {mode :: Type} {hasRule :: StructRule -> mode -> Type} {dual :: mode %U -> mode} {m :: mode} {a :: Type}.
    SeqProof hasRule dual m a ->
    SeqProof hasRule dual m a ->
    Type
data ProofEquiv d1 d2 where
    PERefl :: ProofEquiv d d
    PEStepFwd :: CutStep d1 d2 -> ProofEquiv d1 d2
    PEStepBwd :: CutStep d2 d1 -> ProofEquiv d1 d2
    PETrans :: ProofEquiv d1 d2 -> ProofEquiv d2 d3 -> ProofEquiv d1 d3
criticalPair ::
    forall {mode :: Type} {hasRule :: StructRule -> mode -> Type} {dual :: mode %U -> mode} {m :: mode} {a :: Type}.
    foreach (bw :: BothWeak hasRule dual m) (d1 :: SeqProof hasRule dual m a) (d2 :: SeqProof hasRule dual m a) ->
    ProofEquiv d1 d2
{-# INLINE criticalPair #-}
criticalPair (MkBothWeak wR wL) d1 d2 =
    PETrans
        (PEStepBwd (CSCutWeakenR :: CutStep (SPCut (SPWeakenR wR d1) (SPWeakenL wL d2)) d1))
        (PEStepFwd (CSCutWeakenL :: CutStep (SPCut (SPWeakenR wR d1) (SPWeakenL wL d2)) d2))

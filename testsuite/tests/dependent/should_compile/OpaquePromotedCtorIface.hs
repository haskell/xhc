{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}

module OpaquePromotedCtorIface where

import Data.Kind (Type)
import GHC.Matchability (U)
import OpaquePromotedCtorIfaceDefs

check ::
    forall {mode :: Type} {hasRule :: StructRule -> mode -> Type}
           {dual :: mode %U -> mode} {m :: mode} {a :: Type}.
    foreach (bw :: BothWeak hasRule dual m)
            (d1 :: SeqProof hasRule dual m a)
            (d2 :: SeqProof hasRule dual m a) ->
    Bool
check bw d1 d2 = case criticalPair bw d1 d2 of
    PETrans _ _ -> True
    _ -> False

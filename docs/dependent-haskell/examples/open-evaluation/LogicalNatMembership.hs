{-# LANGUAGE DataKinds, DependentTypes, EmptyCase, GADTs, ListTuplePuns, Logical #-}

module LogicalNatMembership (Dec (..), Any (..), decEqNatLogical, findNat) where

import Data.Decision (Dec (..))
import Data.List.Dependent.All (Any (..), Elem)
import Data.Nat.Dependent (Nat (..))
import Data.Type.Equality ((:~:) (Refl))

-- | Decide equality under two retained logical premises.
decEqNatLogical :: foreach (m :: Nat) (n :: Nat) -> Dec (m :~: n)
decEqNatLogical m n = case m of
    Zero -> case n of
        Zero -> Yes Refl
        Succ _ -> No (\eq -> case eq of {})
    Succ m' -> case n of
        Zero -> No (\eq -> case eq of {})
        Succ n' -> case decEqNatLogical m' n' of
            Yes Refl -> Yes Refl
            No different -> No (\Refl -> different Refl)

-- | Return a position witness or a refutation. The empty row ignores n.
findNat :: foreach (n :: Nat) (ns :: [Nat]) -> Dec (Elem n ns)
findNat _ [] = No (\ix -> case ix of {})
findNat n (m : ms) = case decEqNatLogical n m of
    Yes Refl -> Yes (Here Refl)
    No different -> case findNat n ms of
        Yes present -> Yes (There present)
        No absent -> No (\ix -> case ix of
            Here eq -> different eq
            There later -> absent later)

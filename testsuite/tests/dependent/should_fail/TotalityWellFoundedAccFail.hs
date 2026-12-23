{-# LANGUAGE DataKinds, DependentTypes, GADTs, PolyKinds, RankNTypes #-}
-- Improper use of Acc and non-recursive polymorphic higher-order fields must
-- still be rejected by totality checking.
module TotalityWellFoundedAccFail where

import Data.Kind (Type)

data Nat = Zero | Succ Nat

data Acc (r :: a -> a -> Type) (x :: a) where
  Acc :: (forall y. r y x -> Acc r y) -> Acc r x

-- Does not decrease: passes the original Acc unchanged.
badAcc :: Acc r x -> Nat
badAcc acc@(Acc _) = badAcc acc

-- Does not decrease: re-wraps the same Acc constructor.
badAccRewrap :: Acc r x -> Nat
badAccRewrap (Acc f) = badAccRewrap (Acc f)

-- Non-recursive polymorphic field: f w can return w itself (e.g. WrapId id).
data WrapId = WrapId (forall a. a -> a)

badWrapId :: WrapId -> Nat
badWrapId w@(WrapId f) = badWrapId (f w)

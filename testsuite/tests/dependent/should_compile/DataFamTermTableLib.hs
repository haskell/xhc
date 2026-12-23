{-# LANGUAGE DataKinds, DependentTypes, GADTs, TypeFamilies #-}

module DataFamTermTableLib where

data Nat = Z | S Nat

data family DF a
data instance DF Bool = DT | DU Bool

f :: DF Bool -> Nat -> Nat
f DT n = n
f (DU True) n = S n
f (DU False) n = S (S n)

data family DP a
data instance DP (Maybe b) = DPN | DPC b

gp :: DP (Maybe Bool) -> Nat -> Nat
gp DPN n = n
gp (DPC _) n = S n

missing :: DF Bool -> Nat -> Nat
missing DT n = n

unknown :: DF a -> Nat -> Nat
unknown _ n = n

gq :: forall b. DP (Maybe b) -> Nat -> Nat
gq DPN n = n
gq (DPC _) n = S n

data instance DF Int = DIN | DIJ !Bool

strict :: DF Int -> Nat -> Nat
strict DIN n = S n
strict _ n = n

data family DA a
data instance DA a = DAN | DAJ a

anyInstance :: forall a. DA a -> Nat -> Nat
anyInstance DAN n = n
anyInstance (DAJ _) n = S n

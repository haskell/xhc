{-# LANGUAGE DataKinds, DependentTypes, GADTs, NoListTuplePuns #-}

-- Functions that match a constructor with a strict field. Their tables
-- force the field, so a call reduces when the field is a constructor.
-- StrictFieldTermTable uses the tables from another module.
module StrictFieldTermTableLib
  ( Nat (..), KR (..), SB (..), SP (..), Fields (..), Box (..)
  , fk (..), fk2 (..), fb (..), fp (..), choose (..)
  ) where

import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

-- A constructor with a fixed index and a strict field.
data KR (n :: Nat) where
  KRZ :: !Bool -> KR Z
  KRS :: Bool -> KR (S Z)

fk :: forall (n :: Nat). KR n -> Nat
fk (KRZ _) = Z
fk (KRS _) = S Z

fk2 :: forall (n :: Nat). KR n -> Nat -> Nat
fk2 (KRZ _) m = m
fk2 (KRS _) m = S m

-- A vanilla constructor with a strict field.
data SB = MkSB !Bool | NoSB

fb :: SB -> Nat -> Nat
fb (MkSB True) m = S m
fb (MkSB False) m = m
fb NoSB m = S (S m)

-- A strict field of a parameter type, at a closed type.
data SP a = MkSP !a

fp :: SP Bool -> Nat -> Nat
fp (MkSP _) m = m

lK :: forall (m :: Nat). fk2 (KRZ True) m :~: m
lK = Refl

lB :: forall (m :: Nat). fb (MkSB False) m :~: m
lB = Refl

-- The catch-all branch forces both strict fields below MkBox.
data Fields = Both !Bool !Bool | Neither
data Box = MkBox !Fields | Empty

choose :: Box -> Nat -> Nat
choose Empty n = S n
choose _ n = n

chosen :: forall (n :: Nat). choose (MkBox (Both False True)) n :~: n
chosen = Refl

chosenNeither :: forall (n :: Nat). choose (MkBox Neither) n :~: n
chosenNeither = Refl

-- Forcing MkPayload does not force its lazy field.
data Payload = MkPayload Bool
data ForcedPayload = MkForcedPayload {-# NOUNPACK #-} !Payload

chooseLazy :: ForcedPayload -> Nat -> Nat
chooseLazy (MkForcedPayload _) n = n

lazyField :: forall (n :: Nat) (b :: Bool). chooseLazy (MkForcedPayload (MkPayload b)) n :~: n
lazyField = Refl

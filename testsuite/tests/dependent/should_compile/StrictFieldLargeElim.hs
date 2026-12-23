{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, NoListTuplePuns #-}

-- A large elimination over a constructor with a strict field. A call
-- reduces when the strict field is a constructor.
module StrictFieldLargeElim where

import Data.Kind (Type)
import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

data KR (n :: Nat) where
  KRZ :: !Bool -> KR Z
  KRS :: Bool -> KR (S Z)

kr :: forall (n :: Nat). KR n -> Type
kr (KRZ _) = Int
kr (KRS _) = Bool

data SB = MkSB !Bool | NoSB

sb :: SB -> Type
sb (MkSB b) = Proxy b
sb NoSB = Char

data SM = MkSM !(Maybe Bool)

sm :: SM -> Type
sm (MkSM _) = Int

-- An earlier row forces the argument, and so its strict field.
sbe :: SB -> Type
sbe NoSB = Int
sbe _ = Bool

data SR = MkSR !Bool

-- A variable at the root does not force the argument.
sr :: SR -> Type
sr _ = Int

pKR :: kr (KRZ True) :~: Int
pKR = Refl

-- A lazy field can be a rigid variable.
pKS :: forall (b :: Bool). kr (KRS b) :~: Bool
pKS = Refl

pSB :: sb (MkSB False) :~: Proxy False
pSB = Refl

pNoSB :: sb NoSB :~: Char
pNoSB = Refl

-- Just b is a constructor. Its field is lazy.
pSM :: forall (b :: Bool). sm (MkSM (Just b)) :~: Int
pSM = Refl

pSR :: forall (b :: Bool). sr (MkSR b) :~: Int
pSR = Refl

pSBE :: sbe (MkSB True) :~: Bool
pSBE = Refl

pNoSBE :: sbe NoSB :~: Int
pNoSBE = Refl

newtype N = MkN Bool

data SN = MkSN !N | NoSN

-- The newtype field is forced. A closed call still reduces.
sn :: SN -> Type
sn NoSN = Int
sn _ = Bool

pSN :: sn (MkSN (MkN True)) :~: Bool
pSN = Refl

data D2 = MkD2 SB

-- The first row forces the strict field of MkSB below MkD2. A closed call
-- still reduces.
d2 :: D2 -> Type
d2 (MkD2 NoSB) = Int
d2 _ = Bool

pD2 :: d2 (MkD2 (MkSB False)) :~: Bool
pD2 = Refl


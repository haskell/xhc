{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, NoListTuplePuns #-}

-- The calls stay stuck. The term call evaluates the strict field.
module StrictFieldLargeElimFail where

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

-- The match of NoSB evaluates the argument, and so its strict field.
sbe :: SB -> Type
sbe NoSB = Int
sbe _ = Bool

-- The values of the field type cannot be listed, so the tables decline.
data SP a = MkSP !a

sp :: forall a. SP a -> Type
sp (MkSP _) = Int

data SI = MkSI !Int

si :: SI -> Type
si (MkSI _) = Int

-- The field types reach themselves through strict fields, so the tables
-- decline.
data SL = MkSL !SL

sl :: SL -> Type
sl (MkSL _) = Int

data SN = SZ | SSucc !SN

sn :: SN -> Type
sn SZ = Int
sn (SSucc _) = Bool

data MA = MkMA !MB | NoMA

data MB = MkMB !MA

ma :: MA -> Type
ma (MkMA _) = Int
ma NoMA = Bool

-- The match of SZ evaluates the whole spine.
snc :: SN -> Type
snc SZ = Int
snc _ = Bool

rKR :: forall (b :: Bool). kr (KRZ b) :~: Int
rKR = Refl

rSB :: forall (b :: Bool). sb (MkSB b) :~: Proxy b
rSB = Refl

rSM :: forall (m :: Maybe Bool). sm (MkSM m) :~: Int
rSM = Refl

rSP :: forall (x :: Bool). sp (MkSP x) :~: Int
rSP = Refl

rSI :: forall (i :: Int). si (MkSI i) :~: Int
rSI = Refl

rSL :: forall (x :: SL). sl (MkSL x) :~: Int
rSL = Refl

rSN :: forall (x :: SN). sn (SSucc x) :~: Bool
rSN = Refl

rMA :: forall (x :: MB). ma (MkMA x) :~: Int
rMA = Refl

rSBE :: forall (b :: Bool). sbe (MkSB b) :~: Bool
rSBE = Refl

rSNC :: forall (x :: SN). snc (SSucc x) :~: Bool
rSNC = Refl

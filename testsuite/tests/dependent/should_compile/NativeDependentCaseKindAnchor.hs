{-# LANGUAGE DataKinds, DependentTypes, EmptyCase, GADTs, ScopedTypeVariables, StandaloneKindSignatures, TypeFamilies, TypeOperators #-}
-- | Regression test: a dependent case on an index must anchor any local
-- referenced by an unabstracted kind-dependent value, and DepCallScrut must
-- substitute its alias proof CoVar in CvSubstEnv when generalizing transported
-- types.
module NativeDependentCaseKindAnchor where

import Data.Type.Equality ((:~:) (..))

data Nat = Z | S Nat

data Box = MkBox Nat

data Ty (b :: Box) where
  TA :: Ty b
  TB :: Ty b

type family ForgetB (k :: Nat) (t :: Ty (MkBox k)) :: Nat where
  ForgetB _ TA = Z
  ForgetB _ TB = S Z

forget :: Ty b -> Nat
forget TA = Z
forget TB = S Z

idBox :: Box -> Box
idBox (MkBox n) = MkBox n

data Wrap (n :: Nat) where
  MkWrap :: Wrap n

mkWrapTF :: foreach (k :: Nat) (t :: Ty (MkBox k)) -> Wrap (ForgetB k t)
mkWrapTF _ _ = MkWrap

mkWrapSF :: foreach (k :: Nat) (t :: Ty (MkBox k)) -> Wrap (forget t)
mkWrapSF _ _ = MkWrap

-- 1. Type-family form (previously panicked in checkZappedRedn or failed GHC-83865).
fooTF :: foreach (b :: Box) (k :: Nat) (t :: Ty b) -> (b :~: MkBox k) -> Wrap Z
fooTF b k t Refl =
  case mkWrapTF k t of
    w -> case b of
      MkBox _ -> case t of
        TA -> w
        TB -> MkWrap

-- 2. Pure source-table form without TypeFamilies (previously failed Desugar Core Lint or GHC-83865).
fooSF :: foreach (b :: Box) (k :: Nat) (t :: Ty b) -> (b :~: MkBox k) -> Wrap Z
fooSF b k t Refl =
  case mkWrapSF k t of
    w -> case b of
      MkBox _ -> case t of
        TA -> w
        TB -> MkWrap

-- 3. DepCallScrut with a kind-dependent runtime binder t :: Ty (idBox b).
fooCall :: foreach (b :: Box) (t :: Ty (idBox b)) -> (t :~: TA) -> Wrap (forget t) -> Wrap Z
fooCall b t eq w = case idBox b of
  MkBox _ -> case t of
    TA -> w
    TB -> case eq of {}

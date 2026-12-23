{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE StandaloneKindSignatures #-}

module NativeMixedRetainedWitnessTier where

import Data.Kind (Type)

data Nat = Zero | Succ Nat
data Tier = TierBCI | TierBCK | TierBCIW | TierSK
data Mult = MOne | MMany
data Usage = UZero | UMult Mult

type BinderOk :: Tier -> Nat -> Type
data BinderOk tier n where
    BO_BCI :: BinderOk TierBCI (Succ Zero)
    BO_BCK0 :: BinderOk TierBCK Zero
    BO_BCK1 :: BinderOk TierBCK (Succ Zero)
    BO_BCIW :: BinderOk TierBCIW (Succ n)
    BO_SK :: BinderOk TierSK n

countUsage :: Nat -> Usage
countUsage Zero = UZero
countUsage (Succ Zero) = UMult MOne
countUsage (Succ (Succ _)) = UMult MMany

binderUsageAllowed :: Tier -> Usage -> Bool
binderUsageAllowed TierBCI (UMult MOne) = True
binderUsageAllowed TierBCK UZero = True
binderUsageAllowed TierBCK (UMult MOne) = True
binderUsageAllowed TierBCIW (UMult MOne) = True
binderUsageAllowed TierBCIW (UMult MMany) = True
binderUsageAllowed TierSK UZero = True
binderUsageAllowed TierSK (UMult MOne) = True
binderUsageAllowed TierSK (UMult MMany) = True
binderUsageAllowed _ _ = False

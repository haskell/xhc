{-# LANGUAGE DataKinds, DependentTypes, GADTs, KindSignatures, MagicHash, RankNTypes #-}
module DependentRecordMultiWitnessDeclFail where

import Data.Kind (Type)
import Data.Proxy (Proxy (..))
import GHC.Exts (Int#)

data Nat = Z | S Nat

data Vec (n :: Nat) (a :: Type) where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

data Grid (r :: Nat) (c :: Nat) where
  GNil  :: Grid Z c
  GCons :: Vec c Int -> Grid r c -> Grid (S r) c

-- 1. Missing witness in second constructor.
data BadMissing
  = BM1 { bmTag :: Bool, bmLen :: Nat, bmVec :: Vec bmLen Int }
  | BM2 { bmTag :: Bool, bmOther :: Int }

-- 2. Disjoint witnesses across constructors.
data BadDisjoint
  = BD1 { bdA :: Nat, bdVA :: Vec bdA Int }
  | BD2 { bdB :: Nat, bdVB :: Vec bdB Int }

-- 3. Chained witness depending on an earlier witness.
data BadChain = MkBadChain
  { chN :: Nat
  , chV :: Vec chN Int
  , chP :: Proxy chV
  }

-- 4. Strict multi-constructor where second constructor does not use second witness as witness.
data BadStrictPartial
  = BSP1 { bspR :: Nat, bspC :: Nat, bspG :: !(Grid bspR bspC) }
  | BSP2 { bspR :: Nat, bspC :: Nat, bspV :: !(Vec bspR Int) }

-- 5. Mixed record whose ordinary sibling constructor carries a higher-rank field.
data BadMixedHigherRank
  = BMHR1 { bmhrLen :: Nat, bmhrVec :: Vec bmhrLen Int }
  | BMHR2 { bmhrLen :: Nat, bmhrPoly :: forall a. a -> a }

-- 6. Mixed record whose ordinary sibling constructor carries an unlifted field.
data BadMixedUnlifted
  = BMU1 { bmuLen :: Nat, bmuVec :: Vec bmuLen Int }
  | BMU2 { bmuLen :: Nat, bmuRaw :: Int# }

-- 7. Single-constructor retained record with an unlifted ordinary field.
data BadSingleUnlifted = MkBSU
  { bsuRaw :: Int#
  , bsuLen :: Nat
  , bsuVec :: Vec bsuLen Int
  }

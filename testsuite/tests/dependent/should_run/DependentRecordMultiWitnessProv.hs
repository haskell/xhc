{-# LANGUAGE DataKinds, DependentTypes, GADTs, KindSignatures, TypeOperators #-}
module DependentRecordMultiWitnessProv where

import Data.Kind (Type)
import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat
  deriving (Eq, Show)

natToInt :: Nat -> Int
natToInt Z     = 0
natToInt (S n) = 1 + natToInt n

data Vec (n :: Nat) (a :: Type) where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

vecToList :: Vec n a -> [a]
vecToList VNil         = []
vecToList (VCons x xs) = x : vecToList xs

mapVec :: (a -> b) -> Vec n a -> Vec n b
mapVec _ VNil         = VNil
mapVec f (VCons x xs) = VCons (f x) (mapVec f xs)

zipVec :: Vec n a -> Vec n b -> [(a, b)]
zipVec VNil         VNil         = []
zipVec (VCons x xs) (VCons y ys) = (x, y) : zipVec xs ys

replicateVec :: foreach (n :: Nat) -> a -> Vec n a
replicateVec Z     _ = VNil
replicateVec (S n) x = VCons x (replicateVec n x)

data Grid (r :: Nat) (c :: Nat) where
  GNil  :: Grid Z c
  GCons :: Vec c Int -> Grid r c -> Grid (S r) c

replicateGrid :: foreach (r :: Nat) (c :: Nat) -> Int -> Grid r c
replicateGrid Z     _ _ = GNil
replicateGrid (S r) c x = GCons (replicateVec c x) (replicateGrid r c x)

gridToLists :: Grid r c -> [[Int]]
gridToLists GNil         = []
gridToLists (GCons v rs) = vecToList v : gridToLists rs

mapGrid :: (Int -> Int) -> Grid r c -> Grid r c
mapGrid _ GNil         = GNil
mapGrid f (GCons v rs) = GCons (mapVec f v) (mapGrid f rs)

sameShapeZipGrid :: Grid r c -> Grid r c -> [[(Int, Int)]]
sameShapeZipGrid GNil         GNil         = []
sameShapeZipGrid (GCons v rs) (GCons w ss) = zipVec v w : sameShapeZipGrid rs ss

data PGrid (r :: Nat) (c :: Nat) (a :: Type) where
  PGNil  :: PGrid Z c a
  PGCons :: Vec c a -> PGrid r c a -> PGrid (S r) c a

pgridToLists :: PGrid r c a -> [[a]]
pgridToLists PGNil         = []
pgridToLists (PGCons v rs) = vecToList v : pgridToLists rs

mapPGrid :: (a -> b) -> PGrid r c a -> PGrid r c b
mapPGrid _ PGNil         = PGNil
mapPGrid f (PGCons v rs) = PGCons (mapVec f v) (mapPGrid f rs)

-- 1. Non-first single witness.
data TagVec = MkTagVec
  { tvTag :: Bool
  , tvLen :: Nat
  , tvVec :: Vec tvLen Int
  }

tvLenPromoted :: tvLen ('MkTagVec True (S Z) (VCons (10 :: Int) VNil)) :~: S Z
tvLenPromoted = Refl

zipWithTagVec :: foreach (r :: TagVec) -> Vec (tvLen r) Int -> (Bool, [(Int, Int)])
zipWithTagVec (MkTagVec t _ v) w = (t, zipVec v w)

-- 2. Multi-witness record with non-first, non-adjacent witnesses.
data GridRec = MkGridRec
  { grTag  :: Bool
  , grRows :: Nat
  , grMid  :: Int
  , grCols :: Nat
  , grGrid :: Grid grRows grCols
  , grRow  :: Vec grRows Char
  }

grRowsPromoted :: grRows ('MkGridRec True (S Z) (5 :: Int) Z (GCons VNil GNil) (VCons 'a' VNil)) :~: S Z
grRowsPromoted = Refl

grColsPromoted :: grCols ('MkGridRec True Z (5 :: Int) (S (S Z)) GNil VNil) :~: S (S Z)
grColsPromoted = Refl

zipWithGridRec :: foreach (m :: GridRec) -> Grid (grRows m) (grCols m) -> (Bool, Int, [[(Int, Int)]], [Char])
zipWithGridRec (MkGridRec t _ mid _ g r) other = (t, mid, sameShapeZipGrid g other, vecToList r)

zipWithGridRecNamed :: foreach (m :: GridRec) -> Grid (grRows m) (grCols m) -> [[(Int, Int)]]
zipWithGridRecNamed (MkGridRec { grGrid = g }) other = sameShapeZipGrid g other

-- 3. Grouped multi-witness syntax.
data GroupedGrid = MkGroupedGrid
  { ggRows, ggCols :: Nat
  , ggGrid :: Grid ggRows ggCols
  }

-- 4. Parameterized multi-witness record and type-variable witness.
data PolyRec a b = MkPolyRec
  { prMeta :: a
  , prRows :: Nat
  , prCols :: Nat
  , prGrid :: PGrid prRows prCols b
  }

data VarWit a = MkVarWit
  { vwTag :: Bool
  , vwKey :: a
  , vwPrf :: Proxy vwKey
  }

-- 5. Multi-constructor shared multi-witness record with different field orders.
data MultiRec
  = MRA { mrTag :: Bool, mrRows :: Nat, mrCols :: Nat, mrGrid :: Grid mrRows mrCols }
  | MRB { mrCols :: Nat, mrRows :: Nat, mrGrid :: Grid mrRows mrCols, mrExtra :: Char }

zipMultiRec :: foreach (m :: MultiRec) -> Grid (mrRows m) (mrCols m) -> [[(Int, Int)]]
zipMultiRec (MRA _ _ _ g) other = sameShapeZipGrid g other
zipMultiRec (MRB _ _ g _) other = sameShapeZipGrid g other

-- 6. Lazy multi-constructor with partial witness reference in one branch.
data MultiPartial
  = MPA { mpRows :: Nat, mpCols :: Nat, mpGrid :: Grid mpRows mpCols }
  | MPB { mpRows :: Nat, mpCols :: Nat, mpVec  :: Vec mpRows Int }

-- 7. Mixed lazy records with non-first witness, GADT field, IO field, and
-- lifted newtype witness in ordinary sibling constructors.
data MixedNonFirst
  = MXWith    { mxTag :: Bool, mxLen :: Nat, mxVec :: Vec mxLen Int }
  | MXWithout { mxTag :: Bool, mxLen :: Nat }

data MixedGadt
  = MGA { mgLen :: Nat, mgVec :: Vec mgLen Int }
  | MGB { mgLen :: Nat, mgExtra :: Vec Z Int }

data MixedIO
  = MIOA { mioLen :: Nat, mioVec :: Vec mioLen Int }
  | MIOB { mioLen :: Nat, mioAct :: IO () }

data MixedNewtype
  = MNA { mnSize :: Size, mnGrid :: SGrid mnSize mnSize }
  | MNB { mnSize :: Size }

-- 8. Strict / unpacked non-first & multi-witness records.
data StrictMulti = MkStrictMulti
  { smPair :: {-# UNPACK #-} !(Int, Bool)
  , smUnit :: {-# UNPACK #-} !()
  , smRows :: Nat
  , smAuto :: !Int
  , smCols :: Nat
  , smGrid :: !(Grid smRows smCols)
  }

zipStrictMulti :: foreach (s :: StrictMulti) -> Grid (smRows s) (smCols s) -> (Int, Bool, Int, [[(Int, Int)]])
zipStrictMulti (MkStrictMulti (p, b) () _ a _ g) other = (p, b, a, sameShapeZipGrid g other)

data StrictMultiCon
  = SMA { smcTag :: {-# UNPACK #-} !Int, smcRows :: Nat, smcCols :: Nat, smcGrid :: !(Grid smcRows smcCols) }
  | SMB { smcCols :: Nat, smcRows :: Nat, smcGrid :: !(Grid smcRows smcCols), smcFlag :: !Bool }

zipStrictMultiCon :: foreach (s :: StrictMultiCon) -> Grid (smcRows s) (smcCols s) -> (Int, [[(Int, Int)]])
zipStrictMultiCon (SMA k _ _ g) other = (k, sameShapeZipGrid g other)
zipStrictMultiCon (SMB _ _ g b) other = (if b then 1 else 0, sameShapeZipGrid g other)

-- 9. L10 x L11: non-first multi-witness record with lifted newtype witnesses.
newtype Size = MkSize Nat

data SGrid (r :: Size) (c :: Size) where
  SGNil  :: SGrid ('MkSize Z) c
  SGCons :: Vec n Int -> SGrid ('MkSize r) ('MkSize n) -> SGrid ('MkSize (S r)) ('MkSize n)

sgridToLists :: SGrid r c -> [[Int]]
sgridToLists SGNil         = []
sgridToLists (SGCons v rs) = vecToList v : sgridToLists rs

data NewtypeMulti = MkNewtypeMulti
  { nmTag  :: Bool
  , nmRows :: Size
  , nmCols :: Size
  , nmGrid :: SGrid nmRows nmCols
  }

-- 10. Nested dependent pattern match on leading non-witness and non-first witness,
-- then matching dependent GADT payloads inside the refined branch.
inspectTagVec :: foreach (r :: TagVec) -> Vec (tvLen r) Int -> Int
inspectTagVec (MkTagVec True  Z     v) w = case (v, w) of { (VNil, VNil) -> 0 }
inspectTagVec (MkTagVec False Z     v) w = case (v, w) of { (VNil, VNil) -> 1 }
inspectTagVec (MkTagVec _     (S _) v) w = case (v, w) of { (VCons x _, VCons y _) -> x + y }


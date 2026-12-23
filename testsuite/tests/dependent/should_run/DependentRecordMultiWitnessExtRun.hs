{-# LANGUAGE GHC2024, DependentTypes, NoFieldSelectors, DuplicateRecordFields #-}
{-# LANGUAGE StrictData, LazyFieldAnnotations, OverloadedRecordDot, DeriveAnyClass #-}
{-# LANGUAGE TemplateHaskell, RecordWildCards #-}
module Main where

import Data.Kind (Type)
import qualified Language.Haskell.TH as TH

data Nat = Z | S ~Nat

natToInt :: Nat -> Int
natToInt Z     = 0
natToInt (S n) = 1 + natToInt n

data Vec :: Nat -> Type -> Type where
  VNil  :: Vec Z a
  VCons :: ~a -> ~(Vec n a) -> Vec (S n) a

vlen :: Vec n a -> Int
vlen VNil         = 0
vlen (VCons _ xs) = 1 + vlen xs

data Grid :: Nat -> Nat -> Type where
  GNil  :: Grid Z c
  GCons :: ~(Vec c Int) -> ~(Grid r c) -> Grid (S r) c

gcount :: Grid r c -> Int
gcount GNil         = 0
gcount (GCons v rs) = vlen v + gcount rs

class Labeled a where
  labelOf :: a -> String
  labelOf _ = "labeled"

-- Two distinct multi-witness dependent records sharing field names under
-- StrictData, NoFieldSelectors, DuplicateRecordFields, deriving anyclass.
data GridA = MkGridA
  { tag  :: Bool
  , rows :: Nat
  , cols :: Nat
  , grid :: Grid rows cols
  } deriving anyclass (Labeled)

data GridB = MkGridB
  { tag  :: Int
  , rows :: Nat
  , cols :: Nat
  , grid :: Grid rows cols
  } deriving anyclass (Labeled)

-- Non-first witness record with unique fields for updates under NoFieldSelectors.
data TaggedU = MkTaggedU
  { uTag :: Bool
  , uLen :: Nat
  , uVec :: Vec uLen Int
  } deriving anyclass (Labeled)

-- TH reify + splice round-trip of multi-witness dependent record.
$(do
    TH.TyConI (TH.DataD _ _ _ _ [TH.RecC _ [(_, bT, tT), (fR, bR, tR), (fC, bC, tC), (_, bG, tG)]] _)
      <- TH.reify ''GridA
    let nT = TH.mkName "rTag"
        nR = TH.mkName "rRows"
        nC = TH.mkName "rCols"
        nG = TH.mkName "rGrid"
        substTy (TH.IndexVarT n)
          | n == fR = TH.IndexVarT nR
          | n == fC = TH.IndexVarT nC
        substTy (TH.AppT f a) = TH.AppT (substTy f) (substTy a)
        substTy t             = t
    pure [TH.DataD [] (TH.mkName "ReifiedGrid") [] Nothing
            [TH.RecC (TH.mkName "MkReifiedGrid")
              [(nT, bT, tT), (nR, bR, tR), (nC, bC, tC), (nG, bG, substTy tG)]] []])

-- TH declaration quotation of non-first & multi-witness dependent record.
$([d| data QuotedGrid = MkQuotedGrid
        { qTag  :: Bool
        , qRows :: Nat
        , qCols :: Nat
        , qGrid :: Grid qRows qCols
        } |])

main :: IO ()
main = do
  let g1 = GCons (VCons 1 (VCons 2 VNil)) GNil
      a  = MkGridA { grid = g1, cols = S (S Z), rows = S Z, tag = True }
      b  = MkGridB { grid = g1, cols = S (S Z), rows = S Z, tag = 7 }
      u  = MkTaggedU { uVec = VCons 5 VNil, uLen = S Z, uTag = True }
      u1 = u { uTag = False }
      u2 = u { uLen = Z, uVec = VNil }
      rg = MkReifiedGrid True (S Z) (S (S Z)) g1
      qg = MkQuotedGrid { qGrid = g1, qCols = S (S Z), qRows = S Z, qTag = False }
  print (a.tag, gcount a.grid, labelOf a)
  print (b.tag, gcount b.grid, labelOf b)
  print (u1.uTag, vlen u1.uVec, u2.uTag, vlen u2.uVec, labelOf u2)
  print (rg.rTag, natToInt rg.rRows, natToInt rg.rCols, gcount rg.rGrid)
  print (qg.qTag, natToInt qg.qRows, natToInt qg.qCols, gcount qg.qGrid)

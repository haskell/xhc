{-# LANGUAGE GHC2024, DependentTypes, TemplateHaskell, OverloadedRecordDot #-}
module Main where

import Data.Kind (Type)
import qualified Language.Haskell.TH as TH

data Nat = Z | S Nat

data Vec :: Nat -> Type -> Type where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

vlen :: Vec n a -> Int
vlen VNil         = 0
vlen (VCons _ xs) = 1 + vlen xs

data Sized = MkSized
  { sLen :: Nat
  , sVec :: Vec sLen Int
  }

data Cols a = MkCols
  { cLen :: Nat
  , cVec :: Vec cLen a
  , cTag :: {-# UNPACK #-} !Int
  }

data MultiRec
  = MA { mLen :: Nat, mVec :: Vec mLen Char }
  | MB { mLen :: Nat, mVec :: Vec mLen Char, mExtra :: !Int }

$(do
    TH.TyConI (TH.DataD _ _ _ _ [TH.RecC _ [(fLen, bLen, tLen), (_, bVec, tVec)]] _)
      <- TH.reify ''Sized
    let newLen = TH.mkName "rLen"
        newVec = TH.mkName "rVec"
        substTy (TH.IndexVarT n) | n == fLen = TH.IndexVarT newLen
        substTy (TH.AppT f a)                = TH.AppT (substTy f) (substTy a)
        substTy t                            = t
    pure [TH.DataD [] (TH.mkName "ReifiedSized") [] Nothing
            [TH.RecC (TH.mkName "MkReifiedSized")
              [(newLen, bLen, tLen), (newVec, bVec, substTy tVec)]] []])

$(do
    TH.TyConI (TH.DataD _ _ params _
      [TH.RecC _ [(fLen, bLen, tLen), (_, bVec, tVec), (_, bTag, tTag)]] _)
      <- TH.reify ''Cols
    let newLen = TH.mkName "rcLen"
        newVec = TH.mkName "rcVec"
        newTag = TH.mkName "rcTag"
        substTy (TH.IndexVarT n) | n == fLen = TH.IndexVarT newLen
        substTy (TH.AppT f a)                = TH.AppT (substTy f) (substTy a)
        substTy t                            = t
    pure [TH.DataD [] (TH.mkName "ReifiedCols") params Nothing
            [TH.RecC (TH.mkName "MkReifiedCols")
              [(newLen, bLen, tLen), (newVec, bVec, substTy tVec), (newTag, bTag, tTag)]] []])

$(do
    TH.TyConI (TH.DataD _ _ _ _ [TH.RecC _ fsA, TH.RecC _ fsB] _)
      <- TH.reify ''MultiRec
    let newLen = TH.mkName "rmLen"
        newVec = TH.mkName "rmVec"
        newExt = TH.mkName "rmExtra"
        substTy old (TH.IndexVarT n) | n == old = TH.IndexVarT newLen
        substTy old (TH.AppT f a)               = TH.AppT (substTy old f) (substTy old a)
        substTy _   t                           = t
        [(fLenA, bLenA, tLenA), (_, bVecA, tVecA)] = fsA
        [(fLenB, bLenB, tLenB), (_, bVecB, tVecB), (_, bExtB, tExtB)] = fsB
    pure [TH.DataD [] (TH.mkName "ReifiedMulti") [] Nothing
            [ TH.RecC (TH.mkName "RMA") [(newLen, bLenA, tLenA), (newVec, bVecA, substTy fLenA tVecA)]
            , TH.RecC (TH.mkName "RMB") [(newLen, bLenB, tLenB), (newVec, bVecB, substTy fLenB tVecB), (newExt, bExtB, tExtB)]
            ] []])

$([d| data QuotedSized = MkQuotedSized
        { qLen :: Nat
        , qVec :: Vec qLen Int
        } |])

main :: IO ()
main = do
  let r1 = MkReifiedSized (S Z) (VCons 1 VNil)
      r2 = MkReifiedCols (S (S Z)) (VCons 'x' (VCons 'y' VNil)) 7
      r3 = RMA (S Z) (VCons 'a' VNil)
      r4 = RMB (S (S Z)) (VCons 'b' (VCons 'c' VNil)) 9
      q  = MkQuotedSized (S Z) (VCons 42 VNil)
  print (vlen r1.rVec, vlen r2.rcVec, rcTag r2, vlen r3.rmVec, vlen r4.rmVec, rmExtra r4, vlen q.qVec)

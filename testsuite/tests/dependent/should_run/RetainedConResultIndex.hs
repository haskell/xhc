{-# LANGUAGE DataKinds, DependentTypes, GADTs, KindSignatures, PolyKinds,
             ScopedTypeVariables, TypeApplications, TypeOperators #-}
{-# OPTIONS_GHC -Wincomplete-patterns -Werror #-}
module Main where

import Data.Type.Equality ((:~:)(..))
import RetainedConResultIndexLib

cmpNat :: Nat -> Nat -> Ordering
cmpNat Zero     Zero     = EQ
cmpNat Zero     (Succ _) = LT
cmpNat (Succ _) Zero     = GT
cmpNat (Succ m) (Succ n) = cmpNat m n

natToInt :: Nat -> Int
natToInt Zero     = 0
natToInt (Succ n) = 1 + natToInt n

heapRank :: LeftistHeap cmp lo r -> Int
heapRank HEmpty = 0
heapRank (HNode _ rr _ _) = 1 + natToInt rr

heapRankRefl :: LeftistHeap cmp lo (Succ n) -> (Int, n :~: n)
heapRankRefl (HNode _ rr _ _) = (natToInt rr, Refl)

rbColorTag :: RB cmp lo hi c bh v -> String
rbColorTag RBLeaf = "Leaf"
rbColorTag (RNode _ _ _ _) = "Red"
rbColorTag (BNode _ _ _ _) = "Black"

rbRedVal :: RB cmp lo hi R bh v -> v
rbRedVal (RNode _ v _ _) = v

rbBlackSuccHeight :: RB cmp lo hi B (Succ bh') v -> (v, bh' :~: bh')
rbBlackSuccHeight (BNode _ v _ _) = (v, Refl)

useCombined :: Combined Int R (Succ n) -> (Bool, Int, String)
useCombined (MkCombined f n b) = (f True, natToInt n, show b)

diagProof :: RepeatedMatrix a r1 r2 -> (r1 :~: r2)
diagProof (MkRepeatedMatrix _ _ _) = Refl

main :: IO ()
main = do
  let h0 :: LeftistHeap cmpNat NegInf (Succ Zero)
      h0 = HNode Zero Zero HEmpty HEmpty
      h1 :: LeftistHeap cmpNat NegInf (Succ (Succ Zero))
      h1 = HNode Zero (Succ Zero)
             (HNode (Succ Zero) Zero HEmpty HEmpty)
             (HNode (Succ Zero) Zero HEmpty HEmpty)
      tB :: RB cmpNat NegInf PosInf B (Succ Zero) String
      tB = BNode (Succ Zero) "root"
             (RNode Zero "left" RBLeaf RBLeaf)
             RBLeaf
      tR :: RB cmpNat NegInf PosInf R Zero String
      tR = RNode Zero "red" RBLeaf RBLeaf
      c  :: Combined Int R (Succ (Succ Zero))
      c  = MkCombined not (Succ Zero) (123 :: Int)
      m  :: RepeatedMatrix Int (Succ Zero) (Succ Zero)
      m  = MkRepeatedMatrix (Succ Zero) Zero (VCons VNil VNil)
  print (heapRank h0, fst (heapRankRefl h1))
  putStrLn (rbColorTag tB ++ ":" ++ fst (rbBlackSuccHeight tB) ++ ":" ++ rbRedVal tR)
  print (useCombined c)
  case diagProof m of
    Refl -> putStrLn "diag-ok"

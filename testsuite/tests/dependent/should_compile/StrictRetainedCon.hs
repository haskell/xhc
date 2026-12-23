{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE StrictData #-}
module StrictRetainedCon where

import Data.Proxy (Proxy (Proxy))
import StrictRetainedConDefs

data StrictBox where
  MkStrictBox :: foreach (n :: Nat) -> Proxy n -> StrictBox

data StrictPair a where
  MkStrictPair :: foreach (n :: Nat) -> ~a -> Vec a n -> StrictPair a

useImported :: StrictNode Int -> StrictTree Int -> Int
useImported n t = nodeHead n + treeSize t

mkImported :: StrictNode Int
mkImported = MkStrictNode (S Z) 1 (VCons 2 VNil)

mkImportedTree :: StrictTree Int
mkImportedTree = SBranch Z 10 SLeaf SLeaf

useStrictData :: StrictBox -> StrictPair Int -> Int
useStrictData (MkStrictBox _ Proxy) (MkStrictPair _ x _) = x

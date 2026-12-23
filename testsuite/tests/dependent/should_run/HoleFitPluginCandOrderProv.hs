{-# LANGUAGE DataKinds, GADTs #-}
module HoleFitPluginCandOrderProv where

data Nat = Z | S Nat

data IsZ (n :: Nat) where
  MkIsZ :: IsZ 'Z

proofLem :: IsZ 'Z
proofLem = MkIsZ

polyLem :: a
polyLem = polyLem

polyGreLem :: a
polyGreLem = polyGreLem

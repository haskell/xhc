{-# LANGUAGE DependentTypes #-}
-- A constructor with a strict field cannot carry the equality of a branch.
-- The error names that constructor.
module RetainedRefineUnsupported where

data Nat = Z | S Nat

data V (n :: Nat) where
  VNil :: V Z

data Proxy (a :: k) = Proxy

data SR where
  SLeaf :: SR
  SNode :: foreach (k :: Nat) -> !(V k) -> SR

useSR :: foreach (s :: SR) -> Proxy s
useSR SLeaf = Proxy
useSR (SNode _ _) = Proxy

data StrictOrd where
  SOLeaf :: !Nat -> StrictOrd
  SONode :: foreach (k :: Nat) -> V k -> StrictOrd

useSO :: foreach (s :: StrictOrd) -> Proxy s
useSO (SOLeaf _) = Proxy
useSO (SONode _ _) = Proxy

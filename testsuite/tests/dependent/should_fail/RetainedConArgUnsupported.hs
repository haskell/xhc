{-# LANGUAGE DependentTypes #-}
-- Constructors of datatypes with strict fields cannot be used as retained
-- arguments when the result type mentions the argument.
module RetainedConArgUnsupported where

data Nat = Z | S Nat

data V (n :: Nat) where
  VNil :: V Z

data Proxy (a :: k) = Proxy

data SR where
  SLeaf :: SR
  SNode :: foreach (k :: Nat) -> !(V k) -> SR

useSR :: foreach (s :: SR) -> Proxy s
useSR _ = Proxy

badStrict :: Proxy SLeaf
badStrict = useSR SLeaf

data StrictOrd where
  SOLeaf :: !Nat -> StrictOrd
  SONode :: foreach (k :: Nat) -> V k -> StrictOrd

useSO :: foreach (s :: StrictOrd) -> Proxy s
useSO _ = Proxy

badStrictSibling :: Proxy (SONode Z VNil)
badStrictSibling = useSO (SONode Z VNil)

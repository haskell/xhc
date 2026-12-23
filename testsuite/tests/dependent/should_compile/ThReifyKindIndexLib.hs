{-# LANGUAGE DependentTypes #-}
module ThReifyKindIndexLib where

data Nat = Z | S Nat
data Tag (n :: Nat) = MkTag
data Q (n :: Nat) (t :: Tag n) = MkQ
data P where
  MkP :: foreach (n :: Nat) -> Q n MkTag -> P

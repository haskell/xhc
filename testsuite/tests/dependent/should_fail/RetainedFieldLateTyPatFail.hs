{-# LANGUAGE DependentTypes #-}
-- A type pattern must be at the position of its type binder, after the
-- field n. Each type binder takes at most one type pattern.
module RetainedFieldLateTyPatFail where

data Nat = Z | S Nat

data Tag (n :: Nat) = MkTag

data Q (n :: Nat) (t :: Tag n) = MkQ

data Ix where
  MkIx :: foreach (n :: Nat) -> forall (t :: Tag n). Q n t -> Ix

before :: Ix -> Nat
before (MkIx @t n _) = n

extra :: Ix -> Nat
extra (MkIx n @t @u _) = n

{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE LinearTypes #-}
{-# OPTIONS_GHC -fwrite-source-equations #-}

-- Check that desugaring a retained foreach match followed by a linear argument
-- does not force the linear variable a second time inside a case alternative.
module ForeachLinearArgDesugarLint where

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z m = m
plus (S n) m = S (plus n m)

data LVec (n :: Nat) a where
    LVNil :: LVec Z a
    LVCons :: a %1 -> LVec n a %1 -> LVec (S n) a

lSplitAt :: forall a {m :: Nat}. foreach (k :: Nat) -> LVec (plus k m) a %1 -> (LVec k a, LVec m a)
lSplitAt Z xs = (LVNil, xs)
lSplitAt (S k) (LVCons x xs) = case lSplitAt @a k xs of
    (pre, suf) -> (LVCons x pre, suf)

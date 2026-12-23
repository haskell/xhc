{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
-- Regression test: FloatIn must not float let-bindings past dependent binder
-- types or into proof-bearing case scrutinees or retained arguments.
module FloatInDepBinderAndScrut (floatGuard, floatArg, floatIntoLam) where

data Nat = Z | S Nat

data Vec (n :: Nat) a where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

vlen :: Vec n a -> Int
vlen VNil         = 0
vlen (VCons _ xs) = 1 + vlen xs

useVec :: foreach (n :: Nat) -> Vec n Char -> Int
useVec Z     VNil         = 0
useVec (S k) (VCons _ xs) = 1 + useVec k xs
{-# NOINLINE useVec #-}

floatGuard :: foreach (n :: Nat) -> Bool -> Vec n Char -> Int
floatGuard n b xs =
  let k = S n
  in if b
       then useVec k (VCons 'x' xs)
       else vlen xs

floatArg :: foreach (n :: Nat) -> Vec n Char -> Int
floatArg n xs =
  let m  = S n
      ys = VCons 'y' xs
  in case n of
       Z   -> useVec m ys
       S _ -> useVec m ys + vlen xs

floatIntoLam :: foreach (n :: Nat) -> Vec n Char -> (Vec (S n) Char -> Int) -> Int
floatIntoLam n xs f =
  let k = S n
      g :: Vec k Char -> Int
      g ys = useVec k ys
  in g (VCons 'x' xs) + f (VCons 'y' xs)

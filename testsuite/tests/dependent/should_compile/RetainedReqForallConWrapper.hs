{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LinearTypes #-}
{-# LANGUAGE RequiredTypeArguments #-}
-- Regression test: a retained constructor with a Required forall binder
-- requires a wrapper for its flag cast (wrapper_reqd and valid_result).
module RetainedReqForallConWrapper (Box(..), mkBox, mkBoxHO, boxLen) where

data Nat = Z | S Nat

data Vec (n :: Nat) a where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

data Box where
  MkBox :: forall a -> foreach (n :: Nat) -> Vec n a -> Box

mkBox :: Box
mkBox = MkBox (type Char) (S Z) (VCons 'a' VNil)

useBoxCon :: (forall a -> foreach (n :: Nat) -> Vec n a -> Box) -> Box
useBoxCon f = f (type Char) Z VNil
{-# NOINLINE useBoxCon #-}

mkBoxHO :: Box
mkBoxHO = useBoxCon MkBox

vlen :: Vec n a -> Int
vlen VNil         = 0
vlen (VCons _ xs) = 1 + vlen xs

boxLen :: Box -> Int
boxLen (MkBox (type _) _ xs) = vlen xs

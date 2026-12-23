{-# LANGUAGE DependentTypes #-}
-- The specialiser specialises each Show instance below at a dictionary
-- that is not trivial. The dictionary has native Core, so the simple
-- optimiser simplifies the specialised DFun unfolding. Each type slot of
-- that unfolding is a lambda with a type body.
-- See Note [Type bodies in native beta reduction] in GHC.Core.SimpleOpt.
--
-- The two calls use different indices. Thus each call has its own
-- dictionary expression, and GHC does not share one dictionary binding.
module Main where

import Data.Type.Equality ((:~:) (..))
import GHC.Sigma (Sigma (Pair))

data Nat = Z | S Nat

class NATTY (n :: Nat) where
  natty :: some (k :: Nat) | k :~: n

instance NATTY Z where
  natty = Pair Z Refl

instance NATTY n => NATTY (S n) where
  natty = case natty @n of Pair k Refl -> Pair (S k) Refl

-- | One type slot.
data P (n :: Nat) = P

instance NATTY n => Show (P n) where
  show _ = "P"

-- | Two type slots.
data P2 (n :: Nat) (m :: Nat) = P2

instance (NATTY n, NATTY m) => Show (P2 n m) where
  show _ = "P2"

twice :: Show a => a -> String
twice x = show x ++ show x
{-# NOINLINE twice #-}

main :: IO ()
main = do
  putStrLn (twice (P :: P (S Z)))
  putStrLn (twice (P2 :: P2 Z (S (S Z))))

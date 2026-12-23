{-# LANGUAGE DependentTypes #-}
module Callee (Ix (..), Out (..), OutPair (..), produce (..), producePair (..), wrong (..)) where

data Ix (b :: Bool) where
    Token :: Bool -> Ix b

data Out (b :: Bool) where
    Result :: Bool -> Out b

{-# NOINLINE produce #-}
produce :: forall (b :: Bool). Ix b -> Out b
produce (Token v) = Result v

wrong :: forall (b :: Bool). Ix b -> Out b
wrong (Token _) = Result False

-- Keep both observations so swapping the operands is visible at runtime.
data OutPair (b :: Bool) where
    ResultPair :: Bool -> Bool -> OutPair b

{-# NOINLINE producePair #-}
producePair :: forall (b :: Bool). Ix b -> Ix b -> OutPair b
producePair (Token x) (Token y) = ResultPair x y

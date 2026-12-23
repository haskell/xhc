{-# LANGUAGE BangPatterns, DependentTypes, LinearTypes #-}
module NativeRetainedLinearBangAlias where

import Data.Type.Equality ((:~:))
import NativeRetainedLinearBangProvider

viaCall :: foreach (d :: Nat) (e :: Wrapped (Bounds (Succ d) Zero)) (flag %1 :: Bool) -> (Bool, flag :~: flag)
viaCall _ (Wrap A) !flag = consume flag
viaCall _ (Wrap _) flag = consume flag
viaCall _ Other flag = consume flag

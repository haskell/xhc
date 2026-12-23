{-# LANGUAGE DependentTypes #-}
-- Regression test: -O0 with -fno-omit-interface-pragmas and
-- -fexpose-all-unfoldings must expose Core unfoldings for both ordinary and
-- retained DepFunTy bindings instead of dropping all unfoldings.
module O0DepDropUnfoldings (T(..), f, g) where

import Data.Type.Equality ((:~:) (..))

-- The default (/=) has a stable INLINE unfolding. Once Gentle removes its
-- call through the dictionary, it must no longer be a loop breaker.
data T = A | B deriving Eq

f :: Bool -> Bool
f True  = False
f False = True

g :: forall a. foreach (x :: a) -> x :~: x
g _ = Refl

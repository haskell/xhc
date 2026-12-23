{-# LANGUAGE DataKinds, DependentTypes, GADTs, ScopedTypeVariables, TypeApplications #-}
module NativeScopedOrphanProvider (Choose(..), Tagged, answer, scoped) where

class Choose a where
  choose :: a -> Bool

instance Choose Bool where
  choose = id

data Tagged (b :: Bool) where
  Tagged :: Bool -> Tagged b

tagBool :: foreach (b :: Bool) -> Tagged b
tagBool b = Tagged @b b

{-# NOINLINE scoped #-}
scoped :: forall a. Choose a => foreach (x :: a) -> Tagged (choose x)
scoped x = tagBool (choose x)

{-# NOINLINE [1] answer #-}
answer :: forall (b :: Bool). Tagged b -> Bool
answer _ = True

{-# LANGUAGE DependentTypes #-}

-- Check that an unsigned binding can pass polymorphic certified functions as
-- retained function arguments and generalize cleanly.
module IsoPolyRetainedInfer where

import Data.Type.Equality ((:~:) (Refl))

d :: (a, Either b c) -> Either (a, b) (a, c)
d (a, Left b)  = Left (a, b)
d (a, Right c) = Right (a, c)

u :: Either (a, b) (a, c) -> (a, Either b c)
u (Left (a, b))  = (a, Left b)
u (Right (a, c)) = (a, Right c)

data Iso a b where
    MkIso :: foreach (to :: a -> b) -> foreach (from :: b -> a)
          -> (foreach (x :: a) -> from (to x) :~: x)
          -> (foreach (y :: b) -> to (from y) :~: y)
          -> Iso a b

du :: forall a b c. foreach (x :: Either (a, b) (a, c)) -> d (u x) :~: x
du (Left (_, _))  = Refl
du (Right (_, _)) = Refl

ud :: forall a b c. foreach (y :: (a, Either b c)) -> u (d y) :~: y
ud (_, Left _)  = Refl
ud (_, Right _) = Refl

iso = MkIso u d du ud

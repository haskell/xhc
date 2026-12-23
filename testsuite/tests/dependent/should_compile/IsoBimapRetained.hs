{-# LANGUAGE DependentTypes, TupleSections #-}

-- Check that a function calling an imported class method (Bifunctor Either)
-- can serve as a retained function argument in both signed and unsigned binds.
module IsoBimapRetained where

import Data.Bifunctor (bimap)
import Data.Type.Equality ((:~:) (Refl))

distribute :: (a, Either b c) -> Either (a, b) (a, c)
distribute (a, e) = bimap (a,) (a,) e

u :: Either (a, b) (a, c) -> (a, Either b c)
u (Left (a, b))  = (a, Left b)
u (Right (a, c)) = (a, Right c)

data Iso a b where
    MkIso :: foreach (to :: a -> b) -> foreach (from :: b -> a)
          -> (foreach (x :: a) -> from (to x) :~: x)
          -> (foreach (y :: b) -> to (from y) :~: y)
          -> Iso a b

du :: forall a b c. foreach (x :: Either (a, b) (a, c)) -> distribute (u x) :~: x
du (Left (_, _))  = Refl
du (Right (_, _)) = Refl

ud :: forall a b c. foreach (y :: (a, Either b c)) -> u (distribute y) :~: y
ud (_, Left _)  = Refl
ud (_, Right _) = Refl

isoSigned :: forall a b c. Iso (Either (a, b) (a, c)) (a, Either b c)
isoSigned = MkIso u distribute du ud

isoInferred = MkIso u distribute du ud

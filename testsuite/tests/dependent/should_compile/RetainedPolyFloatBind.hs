{-# LANGUAGE DependentTypes, ListTuplePuns #-}
-- Check that simplLazyBind does not type-abstract floated retained index
-- binders across a type lambda (which would substitute a polymorphic
-- application such as @f_poly @a@ into Core type annotations or retained
-- dependent operands).
module RetainedPolyFloatBind
  ( Iso (..)
  , prodZeroRIso
  , prodZeroLIso
  , prodZeroRIsoInt
  , polyValueFloat
  , localPolyIso
  ) where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))
import Data.Void (Void, absurd)

data Iso a b where
  MkIso
    :: foreach (to :: a -> b)
    -> foreach (from :: b -> a)
    -> (foreach (x :: a) -> from (to x) :~: x)
    -> (foreach (y :: b) -> to (from y) :~: y)
    -> Iso a b

prodZeroRTo :: (a, Void) -> Void
prodZeroRTo (_, v) = v

prodZeroRFrom :: Void -> (a, Void)
prodZeroRFrom = absurd

-- | Polymorphic binding whose retained function arguments float under @/\a@.
prodZeroRIso :: forall a. Iso (a, Void) Void
prodZeroRIso = go prodZeroRTo prodZeroRFrom
  where
    go :: foreach (t :: (a, Void) -> Void) -> foreach (f :: Void -> (a, Void))
       -> Iso (a, Void) Void
    go t f = MkIso t f lr rl
      where
        lr :: foreach (p :: (a, Void)) -> f (t p) :~: p
        lr (_, v) = case v of {}
        rl :: foreach (v :: Void) -> t (f v) :~: v
        rl v = case v of {}

prodZeroLTo :: (Void, a) -> Void
prodZeroLTo (v, _) = v

prodZeroLFrom :: Void -> (Void, a)
prodZeroLFrom = absurd

-- | Symmetric left-zero isomorphism under @/\a@.
prodZeroLIso :: forall a. Iso (Void, a) Void
prodZeroLIso = go prodZeroLTo prodZeroLFrom
  where
    go :: foreach (t :: (Void, a) -> Void) -> foreach (f :: Void -> (Void, a))
       -> Iso (Void, a) Void
    go t f = MkIso t f lr rl
      where
        lr :: foreach (p :: (Void, a)) -> f (t p) :~: p
        lr (v, _) = case v of {}
        rl :: foreach (v :: Void) -> t (f v) :~: v
        rl v = case v of {}

-- | Monomorphic instantiation (simple floating with no type abstraction).
prodZeroRIsoInt :: Iso (Int, Void) Void
prodZeroRIsoInt = prodZeroRIso

-- | Polymorphic value float used in a retained operand and equality proof.
data Box (a :: Type) where
  MkBox :: foreach (xs :: [a]) -> (xs :~: xs) -> Box a

{-# NOINLINE mkEmpty #-}
mkEmpty :: forall a. [a]
mkEmpty = []

polyValueFloat :: forall a. Box a
polyValueFloat = pack (mkEmpty @a)
  where
    pack :: foreach (xs :: [a]) -> Box a
    pack xs = MkBox xs Refl

-- | Local polymorphic let binding whose retained function floats under @/\a@.
localPolyIso :: forall b. (Iso (b, Void) Void, Iso (Void, b) Void)
localPolyIso =
  let isoR :: forall a. Iso (a, Void) Void
      isoR = let t = prodZeroRTo @a
                 f = absurd @(a, Void)
                 lr :: foreach (p :: (a, Void)) -> f (t p) :~: p
                 lr (_, v) = case v of {}
                 rl :: foreach (v :: Void) -> t (f v) :~: v
                 rl v = case v of {}
             in MkIso t f lr rl
  in (isoR @b, prodZeroLIso @b)

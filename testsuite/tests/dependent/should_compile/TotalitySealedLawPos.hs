{-# LANGUAGE DataKinds, DependentTypes, GADTs, PolyKinds, TypeFamilies, TypeOperators #-}
-- Check that sealed equational-law existentials (such as Assoc and algebraic
-- operation bundles) and promoted pair views pass strict positivity checking.
module TotalitySealedLawPos where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (..))
import GHC.Matchability (U)

-- 1. Polymorphic associative law with existential operation.
data Assoc a where
  MkAssoc :: forall a (op :: a -> a -> a).
             (foreach (x :: a) -> op (op x x) x :~: x) -> Assoc a

-- 2. Promoted pair view with polymorphic existential endpoints.
data PairView (u :: Type) (v :: Type) (p :: (u, v)) where
  MkPairView :: forall {u :: Type} {v :: Type} {p :: (u, v)} (x :: u) (y :: v).
                (p :~: '(x, y)) -> PairView u v p

-- 3. Algebraic bundles with Inspect and nested law containers.
data Inspect (lhs :: b) where
  Reveal :: foreach (y :: b) -> (lhs :~: y) -> Inspect lhs

type Associative :: forall a. (a %U -> a %U -> a) -> Type
type Associative @a op =
  foreach (x :: a) -> foreach (y :: a) -> foreach (z :: a) ->
  op (op x y) z :~: op x (op y z)

type Commutative :: forall a. (a %U -> a %U -> a) -> Type
type Commutative @a op =
  foreach (x :: a) -> foreach (y :: a) -> op x y :~: op y x

type LeftIdentity :: forall a. (a %U -> a %U -> a) -> a -> Type
type LeftIdentity @a op e = foreach (x :: a) -> op e x :~: x

type RightIdentity :: forall a. (a %U -> a %U -> a) -> a -> Type
type RightIdentity @a op e = foreach (x :: a) -> op x e :~: x

type LeftDistributive :: forall a. (a %U -> a %U -> a) -> (a %U -> a %U -> a) -> Type
type LeftDistributive @a mulOp addOp =
  foreach (x :: a) -> foreach (y :: a) -> foreach (z :: a) ->
  mulOp x (addOp y z) :~: addOp (mulOp x y) (mulOp x z)

type LeftZero :: forall a. (a %U -> a %U -> a) -> a -> Type
type LeftZero @a mulOp z = foreach (x :: a) -> mulOp z x :~: z

data IsSemigroup (op :: a %U -> a %U -> a) where
  MkIsSemigroup :: Associative @a op -> IsSemigroup op

data IsMonoid (op :: a %U -> a %U -> a) (e :: a) where
  MkIsMonoid :: IsSemigroup op
             -> LeftIdentity @a op e
             -> RightIdentity @a op e
             -> IsMonoid op e

data IsCommutativeMonoid (op :: a %U -> a %U -> a) (e :: a) where
  MkIsCommutativeMonoid :: IsMonoid op e
                        -> Commutative @a op
                        -> IsCommutativeMonoid op e

data IsSemiring
       (addOp :: a %U -> a %U -> a) (zeroEl :: a)
       (mulOp :: a %U -> a %U -> a) (oneEl :: a) where
  MkIsSemiring :: IsCommutativeMonoid addOp zeroEl
               -> IsMonoid mulOp oneEl
               -> LeftDistributive @a mulOp addOp
               -> LeftZero @a mulOp zeroEl
               -> IsSemiring addOp zeroEl mulOp oneEl

data SemigroupBundle a where
  MkSemigroup :: forall a (op :: a %U -> a %U -> a).
                 (foreach (x :: a) -> foreach (y :: a) -> Inspect (op x y)) ->
                 IsSemigroup op ->
                 SemigroupBundle a

data MonoidBundle a where
  MkMonoid :: forall a (op :: a %U -> a %U -> a).
              (foreach (x :: a) -> foreach (y :: a) -> Inspect (op x y)) ->
              foreach (e :: a) ->
              IsMonoid op e ->
              MonoidBundle a

data SemiringBundle a where
  MkSemiring :: forall a (addOp :: a %U -> a %U -> a) (mulOp :: a %U -> a %U -> a).
                (foreach (x :: a) -> foreach (y :: a) -> Inspect (addOp x y)) ->
                foreach (zeroEl :: a) ->
                (foreach (x :: a) -> foreach (y :: a) -> Inspect (mulOp x y)) ->
                foreach (oneEl :: a) ->
                IsSemiring addOp zeroEl mulOp oneEl ->
                SemiringBundle a

-- 4. Erased existential identity paired with a sealed operation.
data MonoidLaw a where
  MkMonoidLaw :: forall a (op :: a %U -> a %U -> a) (e :: a).
                 IsMonoid op e -> MonoidLaw a

-- 5. Recursive datatype carrying a sealed equational law alongside recursion.
data RecAssoc a where
  RAEnd  :: RecAssoc a
  RAStep :: forall a (op :: a -> a -> a).
            (foreach (x :: a) -> op (op x x) x :~: x) -> RecAssoc a -> RecAssoc a

{-# TOTAL idAssoc #-}
idAssoc :: Assoc a -> Assoc a
idAssoc x = x

{-# TOTAL idPairView #-}
idPairView :: PairView u v p -> PairView u v p
idPairView x = x

{-# TOTAL idSemigroupBundle #-}
idSemigroupBundle :: SemigroupBundle a -> SemigroupBundle a
idSemigroupBundle x = x

{-# TOTAL idMonoidBundle #-}
idMonoidBundle :: MonoidBundle a -> MonoidBundle a
idMonoidBundle x = x

{-# TOTAL idSemiringBundle #-}
idSemiringBundle :: SemiringBundle a -> SemiringBundle a
idSemiringBundle x = x

{-# TOTAL idMonoidLaw #-}
idMonoidLaw :: MonoidLaw a -> MonoidLaw a
idMonoidLaw x = x

{-# TOTAL lenRecAssoc #-}
lenRecAssoc :: RecAssoc a -> Int
lenRecAssoc RAEnd        = 0
lenRecAssoc (RAStep _ r) = 1 + lenRecAssoc r

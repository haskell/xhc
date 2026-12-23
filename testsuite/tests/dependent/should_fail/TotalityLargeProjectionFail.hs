{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances #-}
-- Each proof takes a type constructor out of a type, and loops. No function is
-- recursive. The comments say where the type constructor comes from.
module TotalityLargeProjectionFail where

import Data.Kind (Type)
import Data.Proxy (Proxy (..))
import Data.Type.Equality (outer, sym, (:~:) (..))

type Falso = Int :~: Bool

-- 1. An equality `a ~ t ()` with an existential `t`.
data R1 a = forall (t :: Type -> Type). MkR1 (a :~: t ()) (t a)
data N1 a = MkN1 (R1 a -> Falso)

not1 :: R1 (N1 ()) -> Falso
not1 r = case r of MkR1 Refl (MkN1 n) -> n r

{-# TOTAL bad1 #-}
bad1 :: Falso
bad1 = not1 (MkR1 Refl (MkN1 not1))

-- 2. The same with a function type in place of the existential.
newtype N2 a = MkN2 (forall (t :: Type -> Type). a :~: t () -> t a -> Falso)

not2 :: forall (t :: Type -> Type). N2 () :~: t () -> t (N2 ()) -> Falso
not2 Refl n = case n of MkN2 k -> k Refl n

{-# TOTAL bad2 #-}
bad2 :: Falso
bad2 = not2 Refl (MkN2 not2)

-- 3. A closed family that matches on a type application.
type family Arg3 (a :: Type) (b :: Type) :: Type where Arg3 (t x) b = t b
newtype N3 a = MkN3 (Arg3 a a -> Falso)

not3 :: N3 (N3 ()) -> Falso
not3 x = case x of MkN3 f -> f x

{-# TOTAL bad3 #-}
bad3 :: Falso
bad3 = not3 (MkN3 not3)

-- 4. A closed family that matches on a parameter of a datatype, behind another
-- family.
data D4 (g :: Type -> Type)
type family Arg4 (a :: Type) (b :: Type) :: Type where Arg4 (D4 g) b = g b
type family Wrap4 (a :: Type) :: Type where Wrap4 a = Arg4 a a
newtype N4 a = MkN4 (Wrap4 a -> Falso)

not4 :: N4 (D4 N4) -> Falso
not4 x = case x of MkN4 f -> f x

{-# TOTAL bad4 #-}
bad4 :: Falso
bad4 = not4 (MkN4 not4)

-- 5. A helper that is polymorphic in the kind.
unProxy :: forall k (a :: k) (b :: k). Proxy a :~: Proxy b -> a :~: b
unProxy Refl = Refl

cast5 :: forall (f :: Type -> Type) g a. f :~: g -> f a -> g a
cast5 Refl x = x

data R5 a = forall (t :: Type -> Type). MkR5 (a :~: Proxy t) (t a)
data N5 a = MkN5 (R5 a -> Falso)

not5 :: R5 (Proxy N5) -> Falso
not5 r = case r of MkR5 e n -> case cast5 (unProxy (sym e)) n of MkN5 k -> k r

{-# TOTAL bad5 #-}
bad5 :: Falso
bad5 = not5 (MkR5 Refl (MkN5 not5))

-- 6. A data kind that stores a type constructor.
data Box = B (Type -> Type)
data D6 (b :: Box)

unD6 :: D6 b :~: D6 c -> b :~: c
unD6 Refl = Refl

-- This step is harmless, because Box is as large as its field.
{-# TOTAL unB #-}
unB :: 'B f :~: 'B g -> f a -> g a
unB Refl x = x

data R6 a = forall (t :: Type -> Type). MkR6 (a :~: D6 ('B t)) (t a)
data N6 a = MkN6 (R6 a -> Falso)

not6 :: R6 (D6 ('B N6)) -> Falso
not6 r = case r of MkR6 e n -> case unB (unD6 (sym e)) n of MkN6 k -> k r

{-# TOTAL bad6 #-}
bad6 :: Falso
bad6 = not6 (MkR6 Refl (MkN6 not6))

-- 7. The step is in a library function.
data R7 a = forall (t :: Type -> Type). MkR7 (a :~: t ()) (t a)
data N7 a = MkN7 (R7 a -> Falso)

not7 :: R7 (N7 ()) -> Falso
not7 r = case r of MkR7 e n -> case cast5 (outer (sym e)) n of MkN7 k -> k r

{-# TOTAL bad7 #-}
bad7 :: Falso
bad7 = not7 (MkR7 Refl (MkN7 not7))

-- 8. The step is under a closed family, so GHC makes one coercion of both.
type family Same (a :: Type) (b :: Type) :: Type where { Same a a = a; Same a b = () }
data R8 a = forall (t :: Type -> Type). MkR8 (a :~: t ()) (Same (t a) (t a))
data N8 a = MkN8 (R8 a -> Falso)

not8 :: R8 (N8 ()) -> Falso
not8 r = case r of MkR8 Refl n -> case n of MkN8 k -> k r

{-# TOTAL bad8 #-}
bad8 :: Falso
bad8 = not8 (MkR8 Refl (MkN8 not8))

-- 9. The family is in a method of a class.
class K9 a where k9 :: Arg3 a a -> Falso
data T9 a = K9 a => MkT9
instance K9 (T9 ()) where k9 x = case x of MkT9 -> k9 @(T9 ()) x

{-# TOTAL bad9 #-}
bad9 :: Falso
bad9 = k9 @(T9 ()) MkT9

-- 10. Parts of a type that hide something large or have an unknown kind.
data Ex = forall (f :: Type -> Type). MkEx (f Int)
data Nest a = NNil | NCons a (Nest (a -> Type))
data PEx (b :: Ex) = PEx
data PNest (b :: Nest Type) = PNest
data PMaybe (b :: Maybe (Type -> Type)) = PMaybe
newtype Compose (f :: Type -> Type) (g :: Type -> Type) a = MkCompose (f (g a))
data Two (g :: Type -> Type) (h :: (Type -> Type) -> Type) = Two

{-# TOTAL unEx #-}
unEx :: PEx b :~: PEx c -> b :~: c
unEx Refl = Refl

{-# TOTAL unNest #-}
unNest :: PNest b :~: PNest c -> b :~: c
unNest Refl = Refl

{-# TOTAL unMaybe #-}
unMaybe :: PMaybe b :~: PMaybe c -> b :~: c
unMaybe Refl = Refl

{-# TOTAL unCompose #-}
unCompose :: Compose f g a :~: Compose f' g a -> f a -> f' a
unCompose Refl x = x

{-# TOTAL unTwo #-}
unTwo :: Two g h :~: Two g' h' -> h Maybe -> h' Maybe
unTwo Refl x = x

-- 11. Families that take the type constructor only out of types, also when
-- another variable has a harmless source.
data E11 (g :: Type -> Type)
data P11 (g :: Type -> Type) = MkP11
type family Twice (a :: Type) (e :: Type) (b :: Type) :: Type where Twice (D4 g) (E11 g) b = g b
type family Mixed (p :: P11 h) (a :: Type) (b :: Type) :: Type where Mixed (MkP11 :: P11 h) (D4 g) b = h (g b)
data UsesTwice a = MkTwice (Twice a a Int -> Int)
data UsesMixed a = MkMixed (Mixed (MkP11 :: P11 Maybe) a Int -> Int)

{-# TOTAL useTwice #-}
useTwice :: UsesTwice a -> Int
useTwice (MkTwice _) = 0

{-# TOTAL useMixed #-}
useMixed :: UsesMixed a -> Int
useMixed (MkMixed _) = 0

-- 12. A promoted datatype hides the type constructor, so the step has no arrow
-- kind. Only the step and its callers are rejected.
data P12 (x :: Box) = MkP12
type family UnB12 (x :: Box) (a :: Type) :: Type where UnB12 ('B f) a = f a
newtype T12 a = MkT12 (forall f. a :~: P12 ('B f) -> f a -> Falso)

{-# TOTAL box12 #-}
box12 :: forall (x :: Box) (y :: Box). P12 x :~: P12 y -> x :~: y
box12 Refl = Refl

{-# TOTAL cong12 #-}
cong12 :: forall (a :: Type) (x :: Box) (y :: Box). x :~: y -> UnB12 y a :~: UnB12 x a
cong12 Refl = Refl

{-# TOTAL cast12 #-}
cast12 :: p :~: q -> p -> q
cast12 Refl v = v

{-# TOTAL use12 #-}
use12 :: T12 (P12 ('B T12)) -> Falso
use12 z = case z of MkT12 g -> g Refl z

step12 :: forall f. P12 ('B T12) :~: P12 ('B f) -> f (P12 ('B T12)) -> Falso
step12 e y = use12 (cast12 (cong12 @(P12 ('B T12)) (box12 e)) y)

{-# TOTAL bad12 #-}
bad12 :: Falso
bad12 = use12 (MkT12 step12)

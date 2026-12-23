{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE EmptyCase #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ListTuplePuns #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeOperators #-}

-- | Retained function equation shapes covering type-abstraction lambdas,
-- interior foralls, function-valued retained binders, dependent GADT columns,
-- mixed variable/constructor matrices, and multi-column leading arguments.
module RetainedEquationShapes where

import Data.Type.Equality ((:~:) (..))
import GHC.Matchability (U)

data Nat = Zero | Succ Nat

data Vec a (n :: Nat) where
  VNil :: Vec a Zero
  VCons :: a -> Vec a n -> Vec a (Succ n)

mapVec :: forall a b (n :: Nat). (a -> b) -> Vec a n -> Vec b n
mapVec _ VNil = VNil
mapVec f (VCons x xs) = VCons (f x) (mapVec f xs)

toListVec :: forall a (n :: Nat). Vec a n -> [a]
toListVec VNil = []
toListVec (VCons x xs) = x : toListVec xs

-- 1. Type abstraction before constructor pattern on an indexed retained binder
data R (n :: Nat) = MkR1 Nat | MkR2 Nat

unR :: forall (n :: Nat). R n -> Nat
unR (MkR1 x) = x
unR (MkR2 x) = x

data LawR where
  MkLawR :: (forall (n :: Nat). foreach (v :: R n) -> unR v :~: unR v) -> LawR

tyAbsMultiCon :: LawR
tyAbsMultiCon = MkLawR (\cases @n (MkR1 _) -> Refl; @n (MkR2 _) -> Refl)

data WrapVec (n :: Nat) a = MkWrapVec (Vec a n)

mapWrapVec :: forall (n :: Nat) a b. (a -> b) -> WrapVec n a -> WrapVec n b
mapWrapVec f (MkWrapVec xs) = MkWrapVec (mapVec f xs)

mapVecLaw :: forall a b (n :: Nat) (h :: a %U -> b). foreach (xs :: Vec a n) -> mapVec h xs :~: mapVec h xs
mapVecLaw _ = Refl

data LawWrap (n :: Nat) where
  MkLawWrap :: (forall a b (h :: a %U -> b). foreach (v :: WrapVec n a) -> mapWrapVec h v :~: mapWrapVec h v) -> LawWrap n

tyAbsWrapVec :: forall (n :: Nat). LawWrap n
tyAbsWrapVec = MkLawWrap (\ @a @b @h (MkWrapVec xs) -> case mapVecLaw @a @b @n @h xs of Refl -> Refl)

-- 2. Variable prefix before interior forall and foreach
data Star (x :: Nat) (y :: Nat) where
  StarRefl :: forall {x :: Nat}. Star x x
  StarStep :: forall {x :: Nat} {y :: Nat}. Star (Succ x) y -> Star x y

lenInner :: Int -> forall {y :: Nat}. foreach (x :: Nat) -> Star x y -> Int
lenInner _ _ StarRefl = 0
lenInner k x (StarStep rest) = lenInner k (Succ x) rest + 1

type LenSyn = forall {y :: Nat}. foreach (x :: Nat) -> Star x y -> Int

lenSyn :: Int -> LenSyn
lenSyn _ _ StarRefl = 0
lenSyn k x (StarStep rest) = lenSyn k (Succ x) rest + 1

-- 3. Function-valued retained binder with later retained GADT column
funVecWild :: forall {n :: Nat}. foreach (f :: Nat -> Nat) -> foreach (v :: Vec Nat n) -> mapVec f v :~: mapVec f v
funVecWild _ VNil = Refl
funVecWild f (VCons _ xs) = case funVecWild f xs of Refl -> Refl

funVecVar :: forall {n :: Nat}. foreach (f :: Nat -> Nat) -> foreach (v :: Vec Nat n) -> mapVec f v :~: mapVec f v
funVecVar f VNil = Refl
funVecVar f (VCons _ xs) = case funVecVar f xs of Refl -> Refl

-- 4. Two function-valued retained binders with ordinary GADT columns
data Hom (f :: Nat %U -> Nat) where
  MkHom :: (f Zero :~: Zero) -> Hom f

homComp :: foreach (g :: Nat -> Nat) -> foreach (f :: Nat -> Nat) -> Hom g -> Hom f -> Int
homComp g f (MkHom _) (MkHom _) = 0

-- 5. Vanilla retained index column paired with dependent GADT retained column
idxDepRes :: forall {a}. foreach (m :: Nat) -> foreach (v :: Vec a m) -> toListVec v :~: toListVec v
idxDepRes Zero VNil = Refl
idxDepRes (Succ m) (VCons _ rest) = case idxDepRes m rest of Refl -> Refl

-- 6. Retained column mixing variable and constructor refined by ordinary GADT
data Le (x :: Nat) (y :: Nat) where
  LeRefl :: forall {n :: Nat}. Le n n
  LeStep :: forall {n :: Nat}. Le (Succ n) n

data Inspect (x :: a) where
  Reveal :: foreach (y :: a) -> y :~: x -> Inspect x

varConGadt :: forall {y :: Nat}. foreach (x :: Nat) -> Le x y -> Inspect y
varConGadt x LeRefl = Reveal x Refl
varConGadt (Succ n) LeStep = Reveal n Refl

-- 7. Leading ordinary arguments before two retained constructor columns
data Pw (xs :: [a]) (ys :: [b]) where
  PNil :: Pw '[] '[]
  PCons :: Pw xs ys -> Pw (x : xs) (y : ys)

buildPw :: forall {a} {b}. Int -> foreach (xs :: [a]) -> foreach (ys :: [b]) -> Maybe (Pw xs ys)
buildPw _ [] [] = Just PNil
buildPw _ [] (_ : _) = Nothing
buildPw _ (_ : _) [] = Nothing
buildPw n (_ : xs) (_ : ys) = case buildPw n xs ys of
  Nothing -> Nothing
  Just rest -> Just (PCons rest)

data ListLE (xs :: [Nat]) (ys :: [Nat]) where
  LNil :: ListLE '[] '[]
  LCons :: forall {x :: Nat} {y :: Nat} {xs :: [Nat]} {ys :: [Nat]}. ListLE xs ys -> ListLE (x : xs) (y : ys)

data Dec p = Yes p | No

decLeHigher :: (foreach (x :: Nat) -> Bool) -> foreach (xs :: [Nat]) -> foreach (ys :: [Nat]) -> ListLE xs ys -> Dec (xs :~: ys)
decLeHigher _ [] [] _ = No
decLeHigher _ [] (_ : _) le = case le of {}
decLeHigher _ (_ : _) [] le = case le of {}
decLeHigher _ (_ : _) (_ : _) (LCons _) = No

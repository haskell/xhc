{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs,
             KindSignatures, PolyKinds, RankNTypes, ScopedTypeVariables,
             StandaloneKindSignatures, TypeApplications, TypeFamilies,
             TypeOperators #-}
module Main where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(..))

type Carrier :: Type -> Type
type family Carrier s

data Nat = Z | S Nat deriving (Eq, Show)

data NatS
type instance Carrier NatS = Nat

data BoolS
type instance Carrier BoolS = Bool

data ProdS (a :: Type) (b :: Type)
type instance Carrier (ProdS a b) = (Carrier a, Carrier b)

data Inspect (x :: a) where
  Reveal :: foreach (v :: a) -> (v :~: x) -> Inspect x

type family ApplyF (a :: Type) (b :: Type) (w :: Type) :: Carrier (ProdS a b)

mySnd :: (u, v) -> v
mySnd (_, y) = y

-- 1. Open-family scrutinee with Given equality from Reveal.
checkSndRefinement
  :: forall a b w r.
     Inspect (ApplyF a b w)
  -> (foreach (y :: Carrier b) -> (mySnd (ApplyF a b w) :~: y) -> r)
  -> r
checkSndRefinement insp k = case insp of
  Reveal pW Refl -> case pW of
    (_, yW) -> k yW Refl

-- 2. Open-family scrutinee with captured dependent value.
data Tag (a :: Type) (b :: Type) (p :: Carrier (ProdS a b)) where
  MkTag :: Tag a b p

refineTag
  :: forall a b r.
     foreach (p :: Carrier (ProdS a b))
  -> Tag a b p
  -> (foreach (x :: Carrier a) -> foreach (y :: Carrier b) -> Tag a b '(x, y) -> r)
  -> r
refineTag p tag k = case p of
  (x, y) -> k x y tag

-- 3. Open-family scrutinee whose reduction relies on a lexical nominal Given.
data TagS (s :: Type) (p :: Carrier s) where
  MkTagS :: TagS s p

refineViaGiven
  :: forall s a b r.
     (s ~ ProdS a b)
  => foreach (p :: Carrier s)
  -> TagS s p
  -> (foreach (x :: Carrier a) -> foreach (y :: Carrier b) -> TagS (ProdS a b) '(x, y) -> r)
  -> r
refineViaGiven p tag k = case p of
  (x, y) -> k x y tag

-- 4. Kind-dependent type variable whose kind mentions the open-family scrutinee.
data ProofTag (a :: Type) (b :: Type) (p :: Carrier (ProdS a b)) (t :: Tag a b p) where
  MkProofTag :: ProofTag a b p t

refineKindDep
  :: forall a b r.
     foreach (p :: Carrier (ProdS a b))
  -> forall (t :: Tag a b p).
     ProofTag a b p t
  -> (foreach (x :: Carrier a) -> foreach (y :: Carrier b)
      -> (Tag a b p :~: Tag a b '(x, y)) -> ProofTag a b p t -> r)
  -> r
refineKindDep p @t pt k = case p of
  (x, y) -> k x y Refl pt

type instance ApplyF NatS BoolS () = '(S Z, True)

main :: IO ()
main = do
  let r1 = checkSndRefinement @NatS @BoolS @() (Reveal (S Z, True) Refl) (\y Refl -> y)
      r2 = refineTag @NatS @BoolS (S (S Z), False) MkTag (\x y MkTag -> (x, y))
      r3 = refineViaGiven @(ProdS NatS BoolS) @NatS @BoolS (Z, True) MkTagS (\_ y MkTagS -> y)
      r4 = refineKindDep @NatS @BoolS (S Z, False) @(MkTag @NatS @BoolS) MkProofTag
             (\x y Refl MkProofTag -> (x, y))
  print r1
  print r2
  print r3
  print r4

{-# LANGUAGE BangPatterns, DependentTypes #-}
module NativeIndexedClauseCoverage where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))

data Nat = Zero | Succ Nat
data Scope = Bounds Nat Nat

type Expr :: Scope -> Type
data Expr s where
  One :: Expr (Bounds d n)
  Two :: Expr (Bounds d n)
  Add :: Expr (Bounds d n) -> Expr (Bounds d n) -> Expr (Bounds d n)
  AtZero :: Expr (Bounds Zero n)

missing :: foreach (d :: Nat) (e :: Expr (Bounds (Succ d) Zero)) -> e :~: e
missing _ One = Refl
missing _ Two = Refl

trailing :: foreach (d :: Nat) (e :: Expr (Bounds (Succ d) Zero)) -> Bool -> e :~: e
trailing _ One flag = flag `seq` Refl
trailing _ Two _ = Refl

complete :: foreach (d :: Nat) (e :: Expr (Bounds (Succ d) Zero)) -> e :~: e
complete _ One = Refl
complete _ Two = Refl
complete _ (Add _ _) = Refl

data Choice = A | B

type Wrapped :: Scope -> Type
data Wrapped s where
  Wrap :: Choice -> Wrapped (Bounds d n)
  OnlyZero :: Wrapped (Bounds Zero n)
  Other :: Wrapped (Bounds d n)

nestedMissing :: foreach (d :: Nat) (e :: Wrapped (Bounds (Succ d) Zero)) -> e :~: e
nestedMissing _ (Wrap A) = Refl
nestedMissing _ (Wrap _) = Refl

nestedComplete :: foreach (d :: Nat) (e :: Wrapped (Bounds (Succ d) Zero)) -> e :~: e
nestedComplete _ (Wrap A) = Refl
nestedComplete _ (Wrap _) = Refl
nestedComplete _ Other = Refl

nestedTrailing :: foreach (d :: Nat) (e :: Wrapped (Bounds (Succ d) Zero)) -> Bool -> e :~: e
nestedTrailing _ (Wrap A) flag = flag `seq` Refl
nestedTrailing _ (Wrap _) _ = Refl

nestedLeading :: Bool -> foreach (d :: Nat) (e :: Wrapped (Bounds (Succ d) Zero)) -> e :~: e
nestedLeading !flag _ (Wrap A) = Refl
nestedLeading _ _ (Wrap _) = Refl

nestedSecond :: Bool -> foreach (d :: Nat) (e :: Wrapped (Bounds (Succ d) Zero)) -> e :~: e
nestedSecond _ _ (Wrap A) = Refl
nestedSecond !_ _ (Wrap _) = Refl

nestedWildcardComplete :: Bool -> foreach (d :: Nat) (e :: Wrapped (Bounds (Succ d) Zero)) -> e :~: e
nestedWildcardComplete _ _ (Wrap A) = Refl
nestedWildcardComplete !_ _ _ = Refl

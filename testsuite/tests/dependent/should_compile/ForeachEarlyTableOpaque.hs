{-# LANGUAGE AllowAmbiguousTypes, DependentTypes #-}

-- Types in this module use functions that get no table. pickI has an
-- invisible foreach. applyF has a foreach in an argument type. loopF has a
-- visible foreach, but its recursion does not terminate. Each use in a
-- type stays an opaque application, and the module compiles.
module ForeachEarlyTableOpaque where

import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

data Sort = STy | SE

data Tm (s :: Sort) where
  Leaf :: Nat -> Tm s

data Repl = Repl (Tm STy) (Tm SE)

pickI :: foreach (s :: Sort). Repl -> Tm s
pickI (Repl _ _) = Leaf Z

applyF :: (foreach (s :: Sort) -> Tm s) -> Tm STy
applyF f = f STy

loopF :: foreach (s :: Sort) -> Nat -> Nat
loopF s n = loopF s (S n)

pickIHere :: forall (r :: Repl). pickI @STy r :~: pickI @STy r
pickIHere = Refl

loopHere :: forall (n :: Nat). loopF STy n :~: loopF STy n
loopHere = Refl

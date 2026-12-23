{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, NoListTuplePuns #-}

-- A large elimination can match a parameter with a case expression, and
-- it can use an as-pattern.
module LargeElimCaseOf where

import Data.Kind (Type)
import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:) (Refl))

data B = B1 | B2

data Nat = Z | S Nat

data KA (n :: Nat) where
  KZ :: KA Z
  KS :: KA (S Z)

pc :: B -> Type
pc x = case x of
  B1 -> Int
  B2 -> Bool

pPc :: pc B2 :~: Bool
pPc = Refl

-- A lambda, then a case.
pl :: B -> Type
pl = \x -> case x of
  B1 -> Int
  B2 -> Bool

pPl :: pl B1 :~: Int
pPl = Refl

-- The second parameter is carried.
p2 :: B -> Type -> Type
p2 x t = case x of
  B1 -> t
  B2 -> Maybe t

pP2 :: p2 B2 Int :~: Maybe Int
pP2 = Refl

-- A case on the second parameter.
q2 :: Type -> B -> Type
q2 t y = case y of
  B1 -> Int
  _ -> t

pQ2 :: q2 Char B2 :~: Char
pQ2 = Refl

-- The scrutinee in an alternative.
h :: B -> Type
h x = case x of
  B1 -> Int
  B2 -> Proxy x

pH :: h B2 :~: Proxy B2
pH = Refl

-- An indexed domain.
fx :: forall (n :: Nat). KA n -> Type
fx k = case k of
  KZ -> Int
  KS -> Bool

pFx :: fx KS :~: Bool
pFx = Refl

-- A source as-pattern.
ha :: B -> Type
ha B1 = Int
ha x@B2 = Proxy x

pHa :: ha B2 :~: Proxy B2
pHa = Refl

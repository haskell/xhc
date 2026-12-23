{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, NoListTuplePuns, PolyKinds, ScopedTypeVariables, StandaloneKindSignatures #-}
module LargeElimColumns where
import Data.Kind (Type)
import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:) (Refl))
k :: Bool -> Bool -> Type
k True True = Int
k _ False = Bool
k False True = Char
r1 :: k True True :~: Int
r1 = Refl
r2 :: k True False :~: Bool
r2 = Refl
r3 :: k False False :~: Bool
r3 = Refl
r4 :: k False True :~: Char
r4 = Refl

same :: Bool -> Bool -> Type
same True True = Int
same _ False = Int
same False True = Bool

s1 :: same True False :~: Int
s1 = Refl

-- The first argument rules out both earlier clauses before either can
-- force the second argument.
split :: Bool -> Bool -> Type
split True True = Int
split True False = Bool
split False _ = Char

shortCircuit :: forall (b :: Bool). split False b :~: Char
shortCircuit = Refl

bound :: Bool -> Bool -> Type
bound True a@True = Maybe (Proxy a)
bound a False = Proxy a
bound False True = Char

keepsFirst :: bound True False :~: Proxy True
keepsFirst = Refl

keepsSecond :: bound True True :~: Maybe (Proxy True)
keepsSecond = Refl

data Key n where
  K0 :: Key False
  K1 :: Key True

indexed :: Key n -> Key n -> Type
indexed K0 K0 = Int
indexed K1 K1 = Bool

sharedIndex0 :: indexed K0 K0 :~: Int
sharedIndex0 = Refl

sharedIndex1 :: indexed K1 K1 :~: Bool
sharedIndex1 = Refl

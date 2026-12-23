{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, NoListTuplePuns, PolyKinds, ScopedTypeVariables, StandaloneKindSignatures #-}
module LargeElimColumnsStuck where
import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))
k :: Bool -> Bool -> Type
k True True = Int
k _ False = Bool
k False True = Char
-- The first row looks at x first.
s1 :: forall (x :: Bool). k x False :~: Bool
s1 = Refl
-- The first row looks at y after True matches.
s2 :: forall (y :: Bool). k True y :~: Int
s2 = Refl
-- The second row looks at y.
s3 :: forall (y :: Bool). k False y :~: Bool
s3 = Refl

same :: Bool -> Bool -> Type
same True True = Int
same _ False = Int
same False True = Bool

s4 :: forall (x :: Bool). same x False :~: Int
s4 = Refl

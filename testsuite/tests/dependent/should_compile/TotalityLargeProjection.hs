{-# LANGUAGE DependentTypes, TypeFamilies #-}
-- Steps that take a part out of a type, where the part is not larger than the
-- type. They stay total.
module TotalityLargeProjection where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (..))

data Nat = Z | S Nat
data Fin (n :: Nat) where { FZ :: Fin (S n); FS :: Fin n -> Fin (S n) }
data Vec (n :: Nat) a where { Nil :: Vec Z a; Cons :: a -> Vec n a -> Vec (S n) a }
data PNat (a :: Nat) = PNat
data PFin (a :: Fin n) = PFin
data PTypes (a :: [Type]) = PTypes
data Index (g :: Nat -> Type) = Index
newtype Compose (f :: Type -> Type) (g :: Type -> Type) a = MkCompose (f (g a))

-- The part has the kind Type.
{-# TOTAL listInj #-}
listInj :: [a] :~: [b] -> a -> b
listInj Refl x = x

{-# TOTAL vecTail #-}
vecTail :: Vec (S n) a -> Vec n a
vecTail (Cons _ xs) = xs

-- The kind of the part holds no types, or it takes only an argument that holds none.
{-# TOTAL sucInj #-}
sucInj :: 'S a :~: 'S b -> PNat a -> PNat b
sucInj Refl x = x

{-# TOTAL finInj #-}
finInj :: 'FS a :~: 'FS b -> PFin a -> PFin b
finInj Refl x = x

{-# TOTAL indexInj #-}
indexInj :: Index g :~: Index h -> g Z -> h Z
indexInj Refl x = x

-- A list of types is as large as a type.
{-# TOTAL typesInj #-}
typesInj :: PTypes b :~: PTypes c -> b :~: c
typesInj Refl = Refl

-- A promoted constructor stores nothing larger than its own kind.
{-# TOTAL justInj #-}
justInj :: 'Just f :~: 'Just g -> f Int -> g Int
justInj Refl x = x

-- The whole type is a type constructor too.
{-# TOTAL composeInj #-}
composeInj :: Compose f g :~: Compose f' g' -> f a -> f' a
composeInj Refl x = x

data Rep (f :: Type -> Type) where { RMaybe :: Rep Maybe; RComp :: Rep f -> Rep g -> Rep (Compose f g) }

{-# TOTAL repLeft #-}
repLeft :: Rep (Compose f g) -> Rep f
repLeft (RComp a _) = a

data All (p :: k -> Type) (xs :: [k]) where { ANil :: All p '[]; ACons :: p x -> All p xs -> All p (x : xs) }

{-# TOTAL allHead #-}
allHead :: forall (p :: (Type -> Type) -> Type) f fs. All p (f : fs) -> p f
allHead (ACons x _) = x

-- The equation does not use the type constructor that its pattern binds.
type family Unwrap (a :: Type) :: Type where Unwrap (f a) = a
data Wrapped a = MkWrapped (Unwrap a -> Nat)

{-# TOTAL applyWrapped #-}
applyWrapped :: Wrapped (Maybe Nat) -> Nat
applyWrapped (MkWrapped f) = f Z

-- The pattern is a type constructor, so it is as large as its parts.
type family LeftOf (h :: Type -> Type) :: Type -> Type where LeftOf (Compose f g) = f

{-# TOTAL viaFamily #-}
viaFamily :: LeftOf (Compose f g) a -> f a
viaFamily x = x

-- Another pattern gives g without such a step, so `D g` only has to match it:
-- g is an argument of the family, or promoted data stores it.
data D (g :: Type -> Type)
data P (g :: Type -> Type) = MkP
data X where { MkX :: forall (g :: Type -> Type). P g -> X }

type family Given (p :: P g) (a :: Type) (b :: Type) :: Type where Given (MkP :: P g) (D g) b = g b
type family Stored (x :: X) (a :: Type) (b :: Type) :: Type where Stored ('MkX ('MkP :: P g)) (D g) b = g b

data UsesGiven g = MkGiven (Given (MkP :: P g) (D g) Nat -> Nat)
data UsesStored = MkStored (Stored ('MkX ('MkP :: P Maybe)) (D Maybe) Nat -> Nat)

{-# TOTAL applyGiven #-}
applyGiven :: UsesGiven Maybe -> Nat
applyGiven (MkGiven f) = f (Just Z)

{-# TOTAL applyStored #-}
applyStored :: UsesStored -> Nat
applyStored (MkStored f) = f (Just Z)

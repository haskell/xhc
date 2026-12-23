{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances #-}
module TotalityLaterInstanceDecls where

import Data.Kind (Type)

data Nat = Z | S Nat

-- The equations are visible in the module of the declaration, or come with the
-- family. An instance from a later module does not change the verdict.
type family Elt a :: Type
type instance Elt Nat = Nat

data Node = Leaf | Node (Elt Nat) Node

data Tagged (n :: Nat) = Tagged

-- The result kind of Size holds no type, so a stuck application is harmless.
type family Size a :: Nat
data Sized = Sized (Tagged (Size Bool))

class Container f where
  type Elem f
  first :: f -> Elem f -> Elem f

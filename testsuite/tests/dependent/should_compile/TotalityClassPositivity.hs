{-# LANGUAGE DependentTypes #-}

-- Classes count as datatypes in the positivity check. These classes and
-- datatypes are strictly positive, so every binding stays total.
module TotalityClassPositivity where

import Data.Kind (Constraint, Type)

data Nat = Zero | Succ Nat

-- A recursive field can quantify over all types, T itself included: T occurs
-- only as the result of the field.
data T = L | C (forall a. a -> T)

{-# TOTAL g #-}
g :: T -> ()
g L     = ()
g (C f) = g (f (C f))

{-# TOTAL closed #-}
closed :: ()
closed = g (C (\_ -> C (\_ -> L)))

-- A method that returns a recursive datatype. The datatype does not refer to
-- the class.
data Tree = Leaf | Node (Nat -> Tree)

class HasTree a where
  tree :: a -> Tree

instance HasTree Tree where
  tree t = t

instance HasTree Nat where
  tree Zero     = Leaf
  tree (Succ n) = Node (\_ -> tree n)

{-# TOTAL leftmost #-}
leftmost :: Tree -> Nat
leftmost Leaf     = Zero
leftmost (Node f) = Succ (leftmost (f Zero))

{-# TOTAL depth #-}
depth :: HasTree a => a -> Nat
depth x = leftmost (tree x)

{-# TOTAL depthTwo #-}
depthTwo :: Nat
depthTwo = depth (Succ (Succ Zero))

-- A class and a datatype that refer to each other. Render occurs in Doc only as
-- an index of a tag, so both are strictly positive.
data Tag (c :: Type -> Constraint) = Tag

class Render a where
  render :: a -> Doc

data Doc = Empty | Line Doc | Branch (Nat -> Doc) | Tagged (Tag Render) Doc

instance Render Nat where
  render Zero     = Empty
  render (Succ n) = Tagged Tag (Line (render n))

instance Render Doc where
  render d = d

{-# TOTAL height #-}
height :: Doc -> Nat
height Empty        = Zero
height (Line d)     = Succ (height d)
height (Branch f)   = Succ (height (f Zero))
height (Tagged _ d) = height d

{-# TOTAL heightOf #-}
heightOf :: Render a => a -> Nat
heightOf x = height (render x)

{-# TOTAL heightTwo #-}
heightTwo :: Nat
heightTwo = heightOf (Succ (Succ Zero))

-- A class that refers to itself. Label occurs only as a phantom argument.
data Named (c :: Type -> Constraint) a = Named a

class Label a where
  label :: a -> Named Label a

instance Label Nat where
  label n = Named n

{-# TOTAL labelled #-}
labelled :: Label a => a -> a
labelled x = case label x of Named y -> y

{-# TOTAL labelTwo #-}
labelTwo :: Nat
labelTwo = labelled (Succ (Succ Zero))

-- A constraint of another class to the left of an arrow is not recursive.
class Monoidal m where
  unit  :: m
  combine :: m -> m -> m

class Folds t where
  foldWith :: Monoidal m => (a -> m) -> t a -> m

data List a = Nil | Cons a (List a)

instance Monoidal Nat where
  unit = Zero
  combine Zero     n = n
  combine (Succ m) n = Succ (combine m n)

instance Folds List where
  foldWith _ Nil         = unit
  foldWith f (Cons x xs) = combine (f x) (foldWith f xs)

{-# TOTAL total #-}
total :: Nat
total = foldWith (\n -> n) (Cons (Succ Zero) (Cons Zero Nil))

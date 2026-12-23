{-# LANGUAGE DependentTypes #-}
-- Existential type variables bound after retained fields. A kind can
-- mention an earlier field, and a later field can mention the variable.
module RetainedFieldExistential where

import Data.Kind (Type)

data Nat = Z | S Nat

data Fin :: Nat -> Type where
  FZ :: Fin (S n)
  FS :: Fin n -> Fin (S n)

data P (n :: Nat) (i :: Fin n) = MkP

data Ix where
  MkIx :: foreach (n :: Nat) -> forall (i :: Fin n). P n i -> Ix

size :: Ix -> Nat
size (MkIx n _) = n

-- A constructed index such as S Z before a type argument with a dependent
-- kind works (IMPLEMENTATION-NOTES C1).
data Tag (n :: Nat) = MkTag

data Q (n :: Nat) (t :: Tag n) = MkQ

data Tagged where
  MkTagged :: foreach (n :: Nat) -> forall (t :: Tag n). Q n t -> Tagged

tagged :: foreach (n :: Nat) -> Tagged
tagged n = MkTagged n @MkTag MkQ

-- A forall and a context between fields.
data Box (a :: Type) where
  MkBox :: foreach (n :: Nat) -> forall b. (b ~ a) => b -> Box a

unbox :: Box a -> a
unbox (MkBox _ x) = x

box :: Box Int
box = MkBox Z 3

-- A type binder after the last field.
data E where
  MkE :: foreach (n :: Nat) -> forall (t :: Tag n). E

eSize :: E -> Nat
eSize (MkE n) = n

-- An ordinary field first, and two equations on the same constructor.
data T2 where
  MkT2 :: Int -> foreach (n :: Nat) -> forall (b :: Type). T2

t2 :: T2 -> Int
t2 (MkT2 i Z) = i
t2 (MkT2 _ (S _)) = 0

-- Type patterns bind the type binders after the fields. The kind of t
-- mentions the field n.
taggedQ :: Tagged -> Nat
taggedQ (MkTagged n @t q) = case (q :: Q n t) of MkQ -> n

-- A kind signature on a type pattern can mention an earlier retained
-- argument, for a function and for a constructor field.
tagFun :: foreach (n :: Nat) -> forall (t :: Tag n). Q n t -> Nat
tagFun n @(t :: Tag n) q = case (q :: Q n t) of MkQ -> n

taggedK :: Tagged -> Nat
taggedK (MkTagged n @(t :: Tag n) q) = case (q :: Q n t) of MkQ -> n

-- The kind of t mentions a field that the pattern does not name.
eZ :: E -> Nat
eZ (MkE Z @t) = case (MkQ :: Q Z t) of MkQ -> Z
eZ (MkE n) = n

-- A type pattern after the last field.
eTag :: E -> Nat
eTag (MkE n @t) = case (MkQ :: Q n t) of MkQ -> n

-- A type binder and a coercion at the same position.
unboxAt :: Box a -> a
unboxAt (MkBox _ @b x) = (x :: b)

-- A constructor pattern on the field refines the type of a later field
-- whose type mentions the type binder. The kind of the binder changes
-- along the refinement.
refineQ :: Tagged -> Int
refineQ (MkTagged Z q) = case q of MkQ -> 0
refineQ _ = 1

taggedZ :: Tagged -> Nat
taggedZ (MkTagged Z @t q) = case (q :: Q Z t) of MkQ -> Z
taggedZ (MkTagged n _) = n

-- A required type binder after a field: construction takes a type
-- argument, and a match binds it at its position.
data W where
  MkW :: foreach (n :: Nat) -> forall (b :: Type) -> b -> W

mkW :: foreach (n :: Nat) -> W
mkW n = MkW n Int 3

wSize :: W -> Nat
wSize (MkW n b x) = case (x :: b) of _ -> n

-- A required binder whose kind mentions the field.
data RT where
  MkRT :: foreach (n :: Nat) -> forall (t :: Tag n) -> Q n t -> RT

rt :: foreach (n :: Nat) -> RT
rt n = MkRT n MkTag MkQ

rtSize :: RT -> Nat
rtSize (MkRT n t q) = case (q :: Q n t) of MkQ -> n

{-# LANGUAGE DependentTypes #-}
-- Non-recursive functions over indexed datatypes. Each one publishes
-- checked equations, so an importer can reduce it in a type.
module NativeNonRecIndexedProv where

data Nat = Z | S Nat

-- A nested datatype.
data Ty (n :: Nat) where
  Var :: Ty n
  Arr :: Ty n -> Ty n -> Ty n
  All :: Ty (S n) -> Ty n

-- A regular indexed datatype.
data L (n :: Nat) where
  LNil :: L n
  LCons :: Nat -> L n -> L n

-- A GADT.
data Fin (n :: Nat) where
  FZ :: Fin (S n)
  FS :: Fin n -> Fin (S n)

-- A plain parameterised datatype.
data Box a = MkBox a | NoBox

nrNested :: Ty n -> Ty n
nrNested (Arr a b) = Arr b a
nrNested t = t

nrRegular :: L n -> L n
nrRegular (LCons x xs) = LCons (S x) xs
nrRegular t = t

nrGadt :: Fin n -> Fin (S n)
nrGadt FZ = FS FZ
nrGadt (FS x) = FS (FS x)

nrParam :: Box a -> Box a
nrParam (MkBox x) = MkBox x
nrParam NoBox = NoBox

nrConst :: Ty n -> Ty n
nrConst _ = Var

nrIdentity :: Ty n -> Ty n
nrIdentity t = t

-- A non-recursive function that calls another function with equations.
nrSwapLeft :: Ty n -> Ty n
nrSwapLeft (Arr a b) = Arr (nrNested a) b
nrSwapLeft t = t

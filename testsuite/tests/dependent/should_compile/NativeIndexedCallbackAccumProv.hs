{-# LANGUAGE DependentTypes #-}
-- Recursive functions whose recursive call changes a callback with a
-- certified call. The row binds the callback with a variable. The
-- renaming chain renameU gives extU its equations.
module NativeIndexedCallbackAccumProv where

data Nat = Z | S Nat

data Fin (n :: Nat) where
  FZ :: Fin (S n)
  FS :: Fin n -> Fin (S n)

data UTerm (n :: Nat) where
  UVar :: Fin n -> UTerm n
  ULam :: UTerm (S n) -> UTerm n
  UApp :: UTerm n -> UTerm n -> UTerm n

extU :: (Fin m -> Fin n) -> Fin (S m) -> Fin (S n)
extU _   FZ     = FZ
extU rho (FS x) = FS (rho x)

renameU :: (Fin m -> Fin n) -> UTerm m -> UTerm n
renameU rho (UVar x)   = UVar (rho x)
renameU rho (ULam b)   = ULam (renameU (extU rho) b)
renameU rho (UApp l r) = UApp (renameU rho l) (renameU rho r)

mapVars :: (Fin m -> Fin m) -> UTerm m -> UTerm m
mapVars f (UVar x)   = UVar (f x)
mapVars f (ULam b)   = ULam (mapVars (extU f) b)
mapVars f (UApp l r) = UApp (mapVars f l) (mapVars f r)

-- The callback and an accumulator both change.
depthU :: (Fin m -> Fin m) -> Nat -> UTerm m -> Nat
depthU _ acc (UVar _)   = acc
depthU f acc (ULam b)   = depthU (extU f) (S acc) b
depthU f acc (UApp l _) = depthU f acc l

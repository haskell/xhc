{-# LANGUAGE DataKinds, DependentTypes, GADTs, ScopedTypeVariables, TypeOperators #-}
module LocalWorkerWrapperProv
  ( Nat(..)
  , sz(..)
  , szSig(..)
  , szLet(..)
  , szEta(..)
  , addL(..)
  , addR(..)
  , flipAdd(..)
  , addAcc(..)
  , len(..)
  , szWithheld
  , bugWhere(..)
  , bugLet(..)
  , dupArg(..)
  , nonDec(..)
  ) where

import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:)(Refl))

data Nat = Z | S Nat

sz :: Nat -> Nat
sz n = go n
  where
    go Z     = Z
    go (S m) = S (go m)

szWithheld :: Nat -> Nat
szWithheld n = go n
  where
    go Z     = Z
    go (S m) = S (go m)

szSig :: Nat -> Nat
szSig n = go n
  where
    go :: Nat -> Nat
    go Z     = Z
    go (S m) = S (go m)

szLet :: Nat -> Nat
szLet n = let go Z = Z; go (S m) = S (go m) in go n

szEta :: Nat -> Nat
szEta = go
  where
    go Z     = Z
    go (S m) = S (go m)

addL :: Nat -> Nat -> Nat
addL x y = go x
  where
    go Z     = y
    go (S m) = S (go m)

addR :: Nat -> Nat -> Nat
addR x y = go y
  where
    go Z     = x
    go (S m) = S (go m)

flipAdd :: Nat -> Nat -> Nat
flipAdd x y = go y x
  where
    go Z     a = a
    go (S m) a = S (go m a)

addAcc :: Nat -> Nat -> Nat
addAcc n acc = go n acc
  where
    go Z     a = a
    go (S m) a = go m (S a)

len :: [a] -> Nat
len xs = go xs
  where
    go []     = Z
    go (_:ys) = S (go ys)

-- Same-module open proofs.
pSz :: forall (n :: Nat). Proxy n -> sz (S n) :~: S (sz n)
pSz _ = Refl

pSzSig :: forall (n :: Nat). Proxy n -> szSig (S n) :~: S (szSig n)
pSzSig _ = Refl

pSzLet :: forall (n :: Nat). Proxy n -> szLet (S n) :~: S (szLet n)
pSzLet _ = Refl

pSzEta :: forall (n :: Nat). Proxy n -> szEta (S n) :~: S (szEta n)
pSzEta _ = Refl

pAddL :: forall (n :: Nat) (m :: Nat). Proxy n -> Proxy m -> addL (S n) m :~: S (addL n m)
pAddL _ _ = Refl

pAddR :: forall (n :: Nat) (m :: Nat). Proxy n -> Proxy m -> addR n (S m) :~: S (addR n m)
pAddR _ _ = Refl

pFlip :: forall (n :: Nat) (m :: Nat). Proxy n -> Proxy m -> flipAdd n (S m) :~: S (flipAdd n m)
pFlip _ _ = Refl

pAcc :: forall (n :: Nat) (a :: Nat). Proxy n -> Proxy a -> addAcc (S n) a :~: addAcc n (S a)
pAcc _ _ = Refl

pLen :: forall a (x :: a) (xs :: [a]). Proxy x -> Proxy xs -> len (x : xs) :~: S (len xs)
pLen _ _ = Refl

-- Soundness controls: these functions must not certify.
-- Capturing a supplied outer argument would alias it with the changing worker parameter.
bugWhere :: Nat -> Nat
bugWhere n = go n
  where
    go Z     = n
    go (S m) = go m

bugLet :: Nat -> Nat
bugLet n = let go Z = n; go (S m) = go m in go n

-- Passing the same outer argument twice violates parameter independence.
dupArg :: Nat -> Nat
dupArg n = go n n
  where
    go Z     y = y
    go (S m) y = go m y

-- Non-decreasing local worker fails size-change termination.
nonDec :: Nat -> Nat
nonDec n = go n
  where
    go Z     = Z
    go (S m) = go (S m)

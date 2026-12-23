{-# LANGUAGE DataKinds, DependentTypes, GADTs, ScopedTypeVariables, TypeOperators #-}
module LocalWorkerWrapper where

import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:)(Refl))
import LocalWorkerWrapperProv

cSz :: forall (n :: Nat). Proxy n -> sz (S n) :~: S (sz n)
cSz _ = Refl

cSzSig :: forall (n :: Nat). Proxy n -> szSig (S n) :~: S (szSig n)
cSzSig _ = Refl

cSzLet :: forall (n :: Nat). Proxy n -> szLet (S n) :~: S (szLet n)
cSzLet _ = Refl

cSzEta :: forall (n :: Nat). Proxy n -> szEta (S n) :~: S (szEta n)
cSzEta _ = Refl

cAddL :: forall (n :: Nat) (m :: Nat). Proxy n -> Proxy m -> addL (S n) m :~: S (addL n m)
cAddL _ _ = Refl

cAddR :: forall (n :: Nat) (m :: Nat). Proxy n -> Proxy m -> addR n (S m) :~: S (addR n m)
cAddR _ _ = Refl

cFlip :: forall (n :: Nat) (m :: Nat). Proxy n -> Proxy m -> flipAdd n (S m) :~: S (flipAdd n m)
cFlip _ _ = Refl

cAcc :: forall (n :: Nat) (a :: Nat). Proxy n -> Proxy a -> addAcc (S n) a :~: addAcc n (S a)
cAcc _ _ = Refl

cLen :: forall a (x :: a) (xs :: [a]). Proxy x -> Proxy xs -> len (x : xs) :~: S (len xs)
cLen _ _ = Refl

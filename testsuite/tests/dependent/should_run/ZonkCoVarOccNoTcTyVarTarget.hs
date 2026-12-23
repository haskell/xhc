{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, TypeOperators #-}
module ZonkCoVarOccNoTcTyVarTarget where

import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (..))

castProxy :: forall a b. (a ~ b) => Proxy a -> Proxy b
castProxy x = x

data Nat = Z | S Nat

data Ty = TDelay Nat | TArr Nat Ty

data Target = TGTDelay Nat | TGTArr Nat Target

closeTy :: Target -> Ty
closeTy (TGTDelay n)   = TDelay n
closeTy (TGTArr a tgt) = TArr a (closeTy tgt)

data CloseValTy (t :: Ty) where
  CVDelay :: CloseValTy (TDelay n)
  CVArr   :: forall (a :: Nat) (inner :: Target). CloseValTy (TArr a (closeTy inner))

mkArr :: forall (a :: Nat) (inner :: Target) (t :: Ty).
         (t ~ TArr a (closeTy inner)) => CloseValTy t
mkArr = CVArr @a @inner

reflStep :: forall (a :: Nat) (b :: Nat). (a ~ b) => a :~: b
reflStep = Refl

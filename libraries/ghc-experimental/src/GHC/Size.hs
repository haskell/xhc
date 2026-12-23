{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE Modifiers #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE SizedTypes #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TypeOperators #-}

-- | Public sized-type primitives and unbounded wrappers for @-XSizedTypes@.
module GHC.Size
  ( Size
  , ExtSize
  , Fin
  , Infty
  , Size0
  , SizeUp
  , SizeMax
  , type (<#)
  , type (<=#)
  , SizeSub#
  , coerceSize
  , coerceSize#
  , Delayed
  , delay
  , delay#
  , force
  , force#
  , closeCo
  , closeCo#
  , CoInf(..)
  , IndInf
  ) where

import GHC.Internal.Size
import GHC.Internal.Types (Type)
import GHC.Matchability (U)

-- | Unbounded coinductive value defined uniformly at every bounded 'Size'.
type CoInf :: (Size %U -> Type) -> Type
newtype CoInf f = CoInf { unCoInf :: forall (i :: Size). f i }

-- | Unbounded inductive value packaged with an erased 'Size' witness.
type IndInf :: (Size %U -> Type) -> Type
type IndInf f = exists (i :: Size). f i

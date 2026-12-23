{-# LANGUAGE Trustworthy #-}

{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitForAll #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE Modifiers #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE SizedTypes #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

{-# OPTIONS_HADDOCK print-explicit-runtime-reps #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  GHC.Internal.Size
-- License     :  see libraries/ghc-internal/LICENSE
--
-- Maintainer  :  ghc-devs@haskell.org
-- Stability   :  internal
-- Portability :  non-portable (GHC Extensions)
--
-- Wired-in sized-type primitives for @-XSizedTypes@.
--
-- All declarations in this module are wired into the compiler. This module
-- must contain no instances and no rewrite rules.
-- See Note [Wired-in sized type primitives] in GHC.Builtin.WiredIn.Size.
-----------------------------------------------------------------------------

module GHC.Internal.Size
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
  ) where

import GHC.Internal.Types

infix 4 <#, <=#

-- | Abstract kind of bounded ordinal sizes for @-XSizedTypes@.
data Size

-- | Abstract kind of extended ordinal sizes (@Fin i@ and @Infty@) for
-- @-XSizedTypes@.
data ExtSize

-- | Embed a bounded 'Size' ordinal into 'ExtSize'.
type Fin :: Size -> ExtSize
type family Fin (i :: Size)

-- | Limit top ordinal in 'ExtSize'.
type Infty :: ExtSize
type family Infty

-- | Zero size ordinal.
type Size0 :: Size
type family Size0

-- | Strict successor of a bounded ordinal size.
type SizeUp :: Size -> Size
type family SizeUp (i :: Size)

-- | Least upper bound of two bounded ordinal sizes.
type SizeMax :: Size -> Size -> Size
type family SizeMax (i :: Size) (j :: Size)

-- | Unboxed zero-bit strict size ordering constraint.
-- The left-hand side always has bounded kind 'Size'; the right-hand side
-- has kind 'Size' or 'ExtSize'.
type (<#) :: forall {k :: Type}. Size -> k -> CONSTRAINT ZeroBitRep
type family (i :: Size) <# (j :: k)

-- | Unboxed zero-bit non-strict size ordering constraint over 'Size' or
-- 'ExtSize'.
type (<=#) :: forall {k :: Type}. k -> k -> CONSTRAINT ZeroBitRep
type family (i :: k) <=# (j :: k)

-- | Unboxed zero-bit directional size subtyping constraint.
type SizeSub# :: forall {r :: RuntimeRep}. TYPE r -> TYPE r -> CONSTRAINT ZeroBitRep
type family SizeSub# (a :: TYPE r) (b :: TYPE r)

-- | Abstract lifted call-by-need delayed computation indexed by a 'Size' or
-- 'ExtSize' bound. The constructor @MkDelayed@ is private; GHC lowers 'delay#'
-- and 'force#' to updatable thunks wrapped in @MkDelayed@.
type Delayed :: forall {k :: Type}. k -> (Size %Unmatchable -> Type) -> Type
data Delayed i f = MkDelayed (Any @Type)
type role Delayed nominal nominal

-- | Primitive directional size cast lowered to the identity in @CoreToStg@.
coerceSize# :: forall {r :: RuntimeRep} (a :: TYPE r) (b :: TYPE r).
               SizeSub# a b => a -> b
coerceSize# = coerceSize#

-- | Directional size cast justified by a proven 'SizeSub#' constraint.
coerceSize :: forall {r :: RuntimeRep} (a :: TYPE r) (b :: TYPE r).
              SizeSub# a b => a -> b
coerceSize = coerceSize#

-- | Primitive constructor for a call-by-need 'Delayed' computation.
delay# :: forall {k :: Type} (i :: k) (f :: Size %Unmatchable -> Type).
          (forall (j :: Size). (j <# i) => f j) -> Delayed i f
delay# = delay#

-- | Build a call-by-need 'Delayed' computation at size bound @i@.
delay :: forall {k :: Type} (i :: k) (f :: Size %Unmatchable -> Type).
         (forall (j :: Size). (j <# i) => f j) -> Delayed i f
delay = delay#

-- | Primitive eliminator for a call-by-need 'Delayed' computation.
force# :: forall {k :: Type} (i :: k) (j :: Size) (f :: Size %Unmatchable -> Type).
          (j <# i) => Delayed i f -> f j
force# = force#

-- | Force a 'Delayed' computation at a strictly smaller size @j <# i@.
force :: forall {k :: Type} (i :: k) (j :: Size) (f :: Size %Unmatchable -> Type).
         (j <# i) => Delayed i f -> f j
force = force#

-- | Primitive coinductive limit introducer lowered to the identity in
-- @CoreToStg@. The target family @c@ must reduce to a strictly positive
-- contravariant coinductive datatype.
closeCo# :: forall (c :: ExtSize %Unmatchable -> Type).
            (forall (i :: Size). c (Fin i)) -> c Infty
closeCo# = closeCo#

-- | Close a uniformly sized coinductive family @forall (i :: Size). c (Fin i)@
-- to its limit @c Infty@. GHC verifies that @c@ is a strictly positive
-- contravariant coinductive datatype.
closeCo :: forall (c :: ExtSize %Unmatchable -> Type).
           (forall (i :: Size). c (Fin i)) -> c Infty
closeCo = closeCo#

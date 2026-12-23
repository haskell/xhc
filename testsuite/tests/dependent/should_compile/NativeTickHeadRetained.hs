{-# LANGUAGE DependentTypes #-}

-- Regression test for transparent source-note and profiling ticks on
-- polymorphic retained constructor and function heads under -g2 and
-- -fprof-auto -fprof-late.
module NativeTickHeadRetained
  ( Ext (..)
  , Range (..)
  , callBounds
  , idFn
  , Iso (..)
  , isoRefl
  , isoReflPrelude
  , Box (..)
  , callBox
  , caseRetained
  ) where

import Data.Proxy (Proxy (..))
import Data.Type.Equality (type (~), (:~:) (..))

data Ext k = NegInf | Key k | PosInf

data Range (lo :: Ext k) (hi :: Ext k) where
  MkRange :: Range lo hi

useBounds :: forall k. foreach (lo :: Ext k) -> foreach (hi :: Ext k) -> Range lo hi -> Range lo hi
useBounds _ _ r = r

callBounds :: forall k. Range (NegInf :: Ext k) (PosInf :: Ext k) -> Range (NegInf :: Ext k) (PosInf :: Ext k)
callBounds r = useBounds NegInf PosInf r

idFn :: forall a. a -> a
idFn x = x

data Iso a b where
  MkIso
    :: foreach (to :: a -> b)
    -> foreach (from :: b -> a)
    -> (foreach (x :: a) -> from (to x) :~: x)
    -> (foreach (y :: b) -> to (from y) :~: y)
    -> Iso a b

isoRefl :: forall a. Iso a a
isoRefl = MkIso idFn idFn (\_ -> Refl) (\_ -> Refl)

isoReflPrelude :: forall a. Iso a a
isoReflPrelude = MkIso id id (\_ -> Refl) (\_ -> Refl)

data Box a where
  MkBox :: forall a. Box [a]

useBox :: forall a. foreach (b :: Box [a]) -> Proxy b
useBox _ = Proxy

callBox :: forall a. Proxy ('MkBox :: Box [a])
callBox = useBox MkBox

caseRetained :: forall a. foreach (i :: Iso a a) -> Proxy i
caseRetained i = case i of
  MkIso _ _ _ _ -> Proxy

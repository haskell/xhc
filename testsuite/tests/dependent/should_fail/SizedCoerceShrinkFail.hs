{-# LANGUAGE DependentTypes, SizedTypes, ScopedTypeVariables, TypeApplications, GADTs #-}
module SizedCoerceShrinkFail where

import Data.Coerce (coerce)
import GHC.Size

data SList (i :: Size) a where
  SNil  :: forall (i :: Size) a. SList i a
  SCons :: forall (i :: Size) (j :: Size) a. (j <# i) => a -> SList j a -> SList i a

{-# COINDUCTIVE Stream #-}
data Stream (i :: Size) a = Stream a (Delayed i (\j -> Stream j a))

-- Size parameters must have Nominal role, blocking Data.Coerce.coerce shrinking.
badCoerce :: forall (i :: Size) (j :: Size) a. SList i a -> SList j a
badCoerce = coerce

-- SizeSub# is directional: inductive datatypes cannot shrink.
badShrinkList :: forall (i :: Size) (j :: Size) a. (j <=# i) => SList i a -> SList j a
badShrinkList = coerceSize

-- SizeSub# is directional: coinductive datatypes cannot widen.
badWidenStream :: forall (i :: Size) (j :: Size) a. (i <=# j) => Stream i a -> Stream j a
badWidenStream = coerceSize

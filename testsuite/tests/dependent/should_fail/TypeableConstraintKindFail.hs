{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PolyKinds #-}
-- Regression test: Typeable requires lifted Type kinds (tcIsLiftedTypeKind),
-- rejecting unlifted kinds such as Int# with a missing Typeable instance.
module TypeableConstraintKindFail where

import GHC.Exts (Int#)
import Type.Reflection (TypeRep, typeRep)

data UProxy (n :: Int#) = UProxy

r :: TypeRep (UProxy 1#)
r = typeRep

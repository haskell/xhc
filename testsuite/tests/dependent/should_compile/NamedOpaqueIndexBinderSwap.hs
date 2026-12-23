{-# LANGUAGE DependentTypes #-}
-- At -O1 the client contains
--   case opTrue of wild { MkOp b co -> k @opTrue opTrue Refl (tagOf opTrue) b }
-- A binder swap of opTrue to wild makes the application ill-typed.
-- See Note [Annotation variables in OccurAnal] in GHC.Core.Opt.OccurAnal.
module NamedOpaqueIndexBinderSwap (check) where

import Data.Type.Equality ((:~:))
import NamedOpaqueIndexAliasLib

check :: (forall (o :: Op). foreach (x :: Op) -> (x :~: o) -> Tag o -> Bool -> Bool) -> Bool
check k = not (withTrue k)

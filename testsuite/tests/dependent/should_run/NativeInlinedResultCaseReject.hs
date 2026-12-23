{-# LANGUAGE CPP #-}
{-# LANGUAGE DependentTypes #-}
module NativeInlinedResultCaseReject where

import Data.Type.Equality ((:~:)(Refl))
import NativeInlinedResultCaseProv

#if defined(CHANGED_BODY)
wrong :: seal (Next (First True) :: Choice '[Z, Z])
         :~: (Box (There Here) (Bit False) :: Package '[Z, Z])
wrong = Refl
#elif defined(NESTED_FIELD)
wrong :: foreach (payload :: Payload) ->
         forceField (Box Here payload :: Package '[Z])
         :~: forcePackage (Box Here payload :: Package '[Z])
wrong _ = Refl
#else
wrong :: forall {xs}. foreach (w :: Package xs) -> forcePackage w :~: ignorePackage w
wrong _ = Refl
#endif

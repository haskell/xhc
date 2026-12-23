{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, NoListTuplePuns #-}

-- Check that calling an uncertified function with retained binders reports a
-- retained-binder diagnostic rather than a misleading zero-arity error.
module ClosedEvalRetainedBinderFail where

import Data.Type.Equality ((:~:) (Refl))
import ClosedEvalRetainedBinderFailDefs

okSNat :: forall (n :: Nat) (s :: SNat n) (x :: Fin (S n)).
          useFinSNat (SS s) (FS x) :~: S (useFinSNat s x)
okSNat = Refl

badRet :: forall (n :: Nat) (x :: Fin (S n)).
          useFinRet (S n) (FS x) :~: S (useFinRet n x)
badRet = Refl

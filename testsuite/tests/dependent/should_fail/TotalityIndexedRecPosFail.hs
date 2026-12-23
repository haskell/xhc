{-# LANGUAGE DataKinds, DependentTypes, GADTs, TypeFamilies, TypeOperators #-}
-- Negative controls for eq_spec-bounded recursive indices in strict positivity:
-- direct negative recursion, equality-linked existentials, higher-kinded
-- existential growth, type-family index erasure, unbounded existentials, and
-- recursive containers passed into negative or swapped parameters must stay
-- non-positive.
module TotalityIndexedRecPosFail where

import Data.Kind (Type)
import Data.Type.Equality ((:~:))

-- Positive base GADTs used to test container instantiations below.
data HC a b where
  HCFn       :: (a -> b) -> HC a b
  HCMapMaybe :: HC a b -> HC (Maybe a) (Maybe b)

data SwapGadt a b where
  SwapFn  :: (a -> b) -> SwapGadt a b
  SwapRec :: SwapGadt b a -> SwapGadt (Maybe a) (Maybe b)

-- 1. Direct negative recursive instantiation.
data BadDirect a b where
  BadDirectFn  :: (a -> b) -> BadDirect a b
  BadDirectRec :: BadDirect (BadDirect a b) b -> BadDirect a b

-- 2. Existential equated to the recursive datatype and passed into a negative
-- parameter.
data BadEqLink a where
  BadEqLinkFn  :: (a -> Int) -> BadEqLink a
  BadEqLinkRec :: (b :~: BadEqLink a) -> BadEqLink b -> BadEqLink a

-- 3. Higher-kinded existential self-application in a recursive index.
data BadHKGrow a where
  BadHKGrowFn  :: (a -> Int) -> BadHKGrow a
  BadHKGrowRec :: forall (c :: Type -> Type). BadHKGrow (c (c ())) -> BadHKGrow (c ())

-- 4. Higher-kinded existential self-application under a generative wrapper.
data BadHKWrap a where
  BadHKWrapFn  :: (a -> Int) -> BadHKWrap a
  BadHKWrapRec :: forall (c :: Type -> Type). BadHKWrap (c (c ())) -> BadHKWrap (Maybe (c ()))

-- 5. Non-injective type family erasing the existential index.
type family Erase (x :: Type) :: Type where
  Erase _ = ()

data BadEraseFam a where
  BadEraseFn  :: (a -> Int) -> BadEraseFam a
  BadEraseRec :: BadEraseFam b -> BadEraseFam (Erase b)

-- 6. Unbounded existential combined with a self-equality constructor (encodes
-- a non-recursive loop if accepted).
data BadUnbounded a where
  BadUnbFn   :: (a -> Int) -> BadUnbounded a
  BadUnbEq   :: (a :~: BadUnbounded ()) -> BadUnbounded a
  BadUnbComp :: BadUnbounded b -> BadUnbounded b -> BadUnbounded a

-- 7. Recursive type passed into the negative parameter of HC.
data WrapHC = MkWrapHC (HC (Maybe WrapHC) Int)

-- 8. Recursive type passed into the swapped parameter of SwapGadt.
data WrapSwap = MkWrapSwap (SwapGadt Int (Maybe WrapSwap))

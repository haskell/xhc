{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE ListTuplePuns #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}

module PolyForEachFunctionInst where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))
import GHC.Types (Matchability (Unmatchable))
import PolyForEachFunctionInstLib

type U = Unmatchable

type FunExt (a :: Type) (b :: Type) =
  forall (f :: a %U -> b) (g :: a %U -> b).
  (foreach (x :: a) -> f x :~: g x) -> f :~: g

type PolyReflSyn (a :: Type) = foreach (x :: a) -> x :~: x

-- 1. Polymorphic foreach instantiated at a function type with a certified top-level function.
polyAtNamedFun :: myNot :~: myNot
polyAtNamedFun = polyId @(Bool -> Bool) myNot

-- 2. Polymorphic foreach synonym instantiated with unannotated (unzonked kind) tyvars.
synMetaKind :: forall a. PolyReflSyn a
synMetaKind _ = Refl

funExtMetaKind :: forall a b c. FunExt (Either a b) c -> FunExt a c -> FunExt b c -> ()
funExtMetaKind _ _ _ = ()

-- 3. Higher-order cong2 instantiated at function types.
cong2Fun
  :: forall a b c
   . foreach (f1 :: a -> c) -> foreach (f2 :: a -> c)
  -> foreach (g1 :: b -> c) -> foreach (g2 :: b -> c)
  -> f1 :~: f2 -> g1 :~: g2 -> '(f1, g1) :~: '(f2, g2)
cong2Fun f1 f2 g1 g2 p q =
  cong2 @(a -> c) @(b -> c) @(a -> c, b -> c) @'(,) f1 f2 g1 g2 p q

-- 4. MkIso instantiated at function types with unannotated tyvars and FunExt.
mkFunIso
  :: forall a b c
   . FunExt (Either a b) c
  -> foreach (to :: (Either a b -> c) -> (a -> c, b -> c))
  -> foreach (from :: (a -> c, b -> c) -> (Either a b -> c))
  -> (foreach (f :: Either a b -> c) -> foreach (e :: Either a b) -> from (to f) e :~: f e)
  -> (foreach (p :: (a -> c, b -> c)) -> to (from p) :~: p)
  -> Iso (Either a b -> c) (a -> c, b -> c)
mkFunIso feE to from gfPt fg =
  MkIso @(Either a b -> c) @(a -> c, b -> c) to from (\f -> feE @(from (to f)) @f (gfPt f)) fg

useFunIso
  :: forall a b c
   . Iso (Either a b -> c) (a -> c, b -> c)
  -> foreach (f :: Either a b -> c)
  -> Bool
useFunIso (MkIso _ _ gf _) f = case gf f of Refl -> True

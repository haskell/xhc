{-# LANGUAGE DependentTypes #-}
-- At -O1 the worker/wrapper join point wrapper for go receives a global named
-- opaque value, a constructor application, a named opaque function, a certified
-- source function, or a partial certified source function as its retained
-- argument. The simplifier must beta-reduce each call so no lambda wraps the
-- join jump.
-- See Note [Retained beta-reduction in simpl_lam] in
-- GHC.Core.Opt.Simplify.Iteration.
module NamedOpaqueIndexBeta
  ( check, checkCon, checkOpaqueFn, checkCertFn, checkPartialFn ) where

import NamedOpaqueIndexAliasLib

check :: (foreach (x :: Op) -> Tag x -> Bool) -> Bool
check k = not (withVal opTrue (\x ->
  let go :: foreach (y :: Op) -> Int -> Tag y -> Bool
      go y 0 t = k y t
      go y n t = go y (n - 1) t
  in go x 3 (tagOf x)))

checkCon :: (foreach (x :: Op) -> Tag x -> Bool) -> Bool
checkCon k = not (
  let go :: foreach (y :: Op) -> Int -> Tag y -> Bool
      go y 0 t = k y t
      go y n t = go y (n - 1) t
  in go (MkOp True) 3 (tagOf (MkOp True)))

checkOpaqueFn :: (foreach (f :: Op -> Op) -> Tag (f opTrue) -> Bool) -> Bool
checkOpaqueFn k =
  let go :: foreach (g :: Op -> Op) -> Int -> Tag (g opTrue) -> Bool
      go g n t = case n of
        0 -> k g t
        _ -> go g (n - 1) t
  in not (go opFun 3 (tagApp opFun opTrue))

checkCertFn :: (foreach (f :: Op -> Op) -> Tag (f opTrue) -> Bool) -> Bool
checkCertFn k =
  let go :: foreach (g :: Op -> Op) -> Int -> Tag (g opTrue) -> Bool
      go g n t = case n of
        0 -> k g t
        _ -> go g (n - 1) t
  in not (go opCert 3 (tagApp opCert opTrue))

checkPartialFn :: (foreach (f :: Op -> Op) -> Tag (f opTrue) -> Bool) -> Bool
checkPartialFn k =
  let go :: foreach (g :: Op -> Op) -> Int -> Tag (g opTrue) -> Bool
      go g n t = case n of
        0 -> k g t
        _ -> go g (n - 1) t
  in not (go (opCert2 True) 3 (tagApp (opCert2 True) opTrue))

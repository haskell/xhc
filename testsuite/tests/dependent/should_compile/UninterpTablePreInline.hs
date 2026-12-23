{-# LANGUAGE DependentTypes #-}

-- Regression test: a non-exported function owning an uninterpreted table
-- (U:mkTag) must not be unconditionally pre-inlined into a retained argument
-- at -O2.
module UninterpTablePreInline (go, goMixed) where

import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat
data Expr = ECon Nat [Nat]
data Box (e :: Expr) where
  MkBox :: foreach (x :: Expr) -> x :~: e -> Box e

{-# NOINLINE witness #-}
witness :: foreach (e :: Expr) -> Maybe (Box e)
witness e = Just (MkBox e Refl)

{-# NOINLINE useExpr #-}
useExpr :: Expr -> Bool
useExpr (ECon _ _) = True

n0 :: Nat
n0 = Z

n1 :: Nat
n1 = S n0

-- Single-use non-exported function with an uninterpreted family table U:mkTag1.
mkTag1 :: Nat -> Expr
mkTag1 i = ECon n1 [i]

-- Used once in an ordinary call and once in a retained argument: after the
-- ordinary call inlines, only the retained occurrence remains.
mkTag2 :: Nat -> Expr
mkTag2 i = ECon n1 [i]

go :: Bool
go = case witness (mkTag1 n0) of
  Just (MkBox _ Refl) -> True
  Nothing -> False

goMixed :: (Bool, Bool)
goMixed =
  ( useExpr (mkTag2 n0)
  , case witness (mkTag2 n0) of
      Just (MkBox _ Refl) -> True
      Nothing -> False
  )

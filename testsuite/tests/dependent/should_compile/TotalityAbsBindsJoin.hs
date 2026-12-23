{-# LANGUAGE DependentTypes, GADTs #-}
{-# OPTIONS_GHC -Werror=incomplete-patterns -Werror=non-total #-}

-- Positive regressions for non-recursive AbsBinds wrappers and irrefutable
-- single-constructor do-bind patterns inside recursive functions:
-- 1. Nested constructor patterns in a polymorphic foreach function over an
--    indexed GADT with do-notation (emitting a polymorphic non-recursive
--    dep_sub_join AbsBinds wrapper and binding a single-constructor GADT in do).
-- 2. Polymorphic non-recursive local helper inside a recursive function.
-- 3. Irrefutable tuple pattern in a do-bind statement.
module TotalityAbsBindsJoin where

data Nat = Z | S Nat

data Flag = M | U

data Expr (s :: Nat) where
  EFlag  :: Flag -> Expr s
  ECast  :: Expr s -> Expr s
  EMatch :: Expr s -> Expr s -> Expr s -> Expr s

data Reduced (tag :: k) (s :: Nat) (e :: Expr s) where
  Reduced :: foreach (e' :: Expr s) -> Reduced tag s e

{-# TOTAL stepExpr #-}
stepExpr :: forall {s :: Nat} tag. foreach (e :: Expr s) -> Maybe (Reduced tag s e)
stepExpr (EMatch (EFlag M) m _) = Just (Reduced m)
stepExpr (EMatch (ECast (EFlag M)) m _) = Just (Reduced m)
stepExpr (EMatch (EFlag U) _ u) = Just (Reduced u)
stepExpr (EMatch (ECast (EFlag U)) _ u) = Just (Reduced u)
stepExpr (EMatch e m u) = do
  Reduced e' <- stepExpr e
  pure (Reduced (EMatch e' m u))
stepExpr (ECast e) = do
  Reduced e' <- stepExpr e
  pure (Reduced (ECast e'))
stepExpr _ = Nothing

{-# TOTAL polyLocalHelper #-}
polyLocalHelper :: Nat -> Nat
polyLocalHelper Z = Z
polyLocalHelper (S n) = helper ()
  where
    helper :: forall a. a -> Nat
    helper _ = polyLocalHelper n

{-# TOTAL tupleBindDo #-}
tupleBindDo :: Nat -> Maybe (Nat, Nat)
tupleBindDo Z = Just (Z, Z)
tupleBindDo (S n) = do
  (a, b) <- tupleBindDo n
  pure (S a, S b)

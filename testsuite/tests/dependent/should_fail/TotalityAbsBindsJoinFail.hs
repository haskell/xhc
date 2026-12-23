{-# LANGUAGE DependentTypes, GADTs #-}

-- Negative controls for non-recursive AbsBinds wrapper inlining and
-- irrefutable single-constructor do-bind checking:
-- 1. Genuine self-recursive local function returned as a value must still fail.
-- 2. Genuine escaping top-level recursion wrapped in a local let must still fail.
-- 3. Polymorphic non-recursive local helper calling the enclosing function on
--    a non-decreasing argument must still fail.
-- 4. Refutable multi-constructor pattern in a do-bind statement must still fail.
-- 5. Single-constructor pattern with a refutable subpattern in do must still fail.
module TotalityAbsBindsJoinFail where

data Nat = Z | S Nat

data Box a = Box a

newtype Id a = Id a

instance Functor Id where
  fmap f (Id x) = Id (f x)

instance Applicative Id where
  pure = Id
  Id f <*> Id x = Id (f x)

instance Monad Id where
  Id x >>= f = f x

instance MonadFail Id where
  fail = error

{-# TOTAL badSelfRecEscape #-}
badSelfRecEscape :: Nat -> (Nat -> Nat)
badSelfRecEscape _ =
  let go :: Nat -> Nat
      go x = go x
  in go

{-# TOTAL badTopEscape #-}
badTopEscape :: Nat -> Nat
badTopEscape n =
  let g = badTopEscape
  in g n

{-# TOTAL badPolyNonDec #-}
badPolyNonDec :: Nat -> Nat
badPolyNonDec n = helper ()
  where
    helper :: forall a. a -> Nat
    helper _ = badPolyNonDec n

{-# TOTAL badRefutableDo #-}
badRefutableDo :: Id (Maybe Nat) -> Id Nat
badRefutableDo m = do
  Just x <- m
  pure x

{-# TOTAL badNestedRefutableDo #-}
badNestedRefutableDo :: Id (Box (Maybe Nat)) -> Id Nat
badNestedRefutableDo m = do
  Box (Just x) <- m
  pure x

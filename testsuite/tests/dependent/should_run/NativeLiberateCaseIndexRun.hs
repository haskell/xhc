{-# LANGUAGE DataKinds, DependentTypes, GADTs, TypeOperators #-}
-- | Regression test: LiberateCase at -O2 must not unroll a recursive function
-- that contains a plain native-index case alternative (which binds fresh
-- fields and a nominal proof CoVar).
module Main (main) where

import Data.Type.Equality ((:~:) (..))

data Nat = Z | S Nat

data Ty = TVar Nat | TUp Ty | TMax Ty Ty

data Mono (x :: Nat) (t :: Ty) where
  MVar :: Mono x (TVar x)
  MUp  :: Mono x t -> Mono x (TUp t)
  MMax :: Mono x a -> Mono x b -> Mono x (TMax a b)

decEq :: foreach (a :: Nat) (b :: Nat) -> Maybe (a :~: b)
decEq Z Z = Just Refl
decEq (S a) (S b) = case decEq a b of
  Just Refl -> Just Refl
  Nothing   -> Nothing
decEq _ _ = Nothing

check :: foreach (x :: Nat) (t :: Ty) -> Maybe (Mono x t)
check x = go
  where
    go :: foreach (t :: Ty) -> Maybe (Mono x t)
    go (TVar y) = case decEq x y of
      Just Refl -> Just MVar
      Nothing   -> Nothing
    go (TUp t0) = case x of
      Z -> case go t0 of
        Just m  -> Just (MUp m)
        Nothing -> Nothing
      S _ -> case go t0 of
        Just m  -> Just (MUp m)
        Nothing -> Nothing
    go (TMax a b) = case go a of
      Just ma -> case go b of
        Just mb -> Just (MMax ma mb)
        Nothing -> Nothing
      Nothing -> Nothing

score :: Maybe (Mono x t) -> Int
score Nothing  = 0
score (Just m) = goM m
  where
    goM :: Mono x t -> Int
    goM MVar       = 1
    goM (MUp a)    = 1 + goM a
    goM (MMax a b) = 1 + goM a + goM b

main :: IO ()
main = print
  ( score (check Z (TUp (TVar Z)))
  , score (check (S Z) (TUp (TMax (TVar (S Z)) (TVar (S Z)))))
  , score (check Z (TUp (TVar (S Z))))
  )

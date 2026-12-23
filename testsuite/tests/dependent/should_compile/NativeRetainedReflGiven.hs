{-# LANGUAGE DependentTypes #-}
module NativeRetainedReflGiven where

import Data.Type.Equality ((:~:) (Refl))

data B = T | F

data K = KA | KB B

data Box (k :: K) where
  Box :: Box k

needsKB :: Box (KB b) -> Int
needsKB Box = 0

data ViewKB (k :: K) where
  ViewKB :: foreach (b :: B) -> k :~: KB b -> ViewKB k

viewKB :: foreach (k :: K) -> Maybe (ViewKB k)
viewKB (KB b) = Just (ViewKB b Refl)
viewKB KA = Nothing

-- The match on 'Refl' gives the Given 'k ~ KB b', where 'b' is a
-- retained field of the view.
useView :: foreach (k :: K) -> Box k -> Int
useView k bx = case viewKB k of
  Just (ViewKB _ Refl) -> needsKB bx
  Nothing -> 1

isKB :: K -> Bool
isKB KA = False
isKB (KB _) = True

-- The same Given under a function with equations.
viewIsKB :: foreach (k :: K) -> ViewKB k -> isKB k :~: True
viewIsKB _ (ViewKB _ Refl) = Refl

data Ty = TBase B | TArr Ty Ty

data Term (t :: Ty) where
  Term :: Term t

domainOf :: Term (TArr a r) -> Term a
domainOf Term = Term

boolDomain :: Term (TArr (TBase T) r) -> Int
boolDomain Term = 0

useTerm :: Term t -> Int
useTerm Term = 0

data IsArr (t :: Ty) where
  IsArr :: foreach (a :: Ty) (r :: Ty) -> t :~: TArr a r -> IsArr t

isArr :: foreach (t :: Ty) -> Maybe (IsArr t)
isArr (TArr a r) = Just (IsArr a r Refl)
isArr (TBase _) = Nothing

-- A Given with two retained fields.
useDomain :: foreach (t :: Ty) -> Term t -> Int
useDomain t f = case isArr t of
  Just (IsArr _ _ Refl) -> useTerm (domainOf f)
  Nothing -> 1

data IsBoolArr (t :: Ty) where
  IsBoolArr :: foreach (r :: Ty) -> t :~: TArr (TBase T) r -> IsBoolArr t

-- A Given with a nested constructor and a retained field.
useBoolDomain :: foreach (t :: Ty) -> Maybe (IsBoolArr t) -> Term t -> Int
useBoolDomain _ (Just (IsBoolArr _ Refl)) f = boolDomain f
useBoolDomain _ Nothing _ = 1

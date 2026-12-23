{-# LANGUAGE DependentTypes, ImplicitParams, TypeFamilies #-}
module Main where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

-- T1-20: GADT data-family instance refinement.
data family DF a
data instance DF (Maybe a) where
  DFNothing :: DF (Maybe Bool)
  DFJust    :: b -> DF (Maybe b)

type family F (x :: DF (Maybe Bool)) :: Type where
  F DFNothing  = Int
  F (DFJust _) = Bool

f :: foreach (x :: DF (Maybe Bool)) -> F x -> Int
f DFNothing n  = n + 1
f (DFJust _) b = if b then 10 else 20

-- T1-21: guards + where bindings + ImplicitParams in a refined dependent case.
fGuards :: foreach (x :: DF (Maybe Bool)) -> F x -> Int
fGuards x v = case x of
  DFNothing
    | w > 5     -> w + v
    | otherwise -> w
    where
      w :: Int
      w = v + 1
  DFJust _
    | v         -> bonus
    | otherwise -> 0
    where
      bonus :: Int
      bonus = 7

fGuardsIP :: foreach (x :: DF (Maybe Bool)) -> F x -> Int
fGuardsIP x v = case x of
  DFNothing
    | ?bias > 0 -> ?bias + v
    | otherwise -> v
    where
      ?bias = v + 2
  DFJust _ -> if v then 1 else 0

-- Also check direct proof-binding use inside a guard and a where clause.
fProofInGuardWhere :: foreach (x :: DF (Maybe Bool)) -> (x :~: DFNothing -> Int) -> Int
fProofInGuardWhere x k = case x of
  DFNothing
    | k Refl > 0 -> res
    | otherwise  -> 0
    where
      res :: Int
      res = k Refl + 100
  DFJust _ -> 99

main :: IO ()
main = do
  print (f DFNothing 41)
  print (f (DFJust True) True)
  print (fGuards DFNothing 10)
  print (fGuards DFNothing 2)
  print (fGuards (DFJust False) True)
  print (fGuardsIP DFNothing 5)
  print (fProofInGuardWhere DFNothing (\Refl -> 5))

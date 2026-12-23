{-# LANGUAGE DependentTypes #-}
module NativeLetAliasCoverageFail where

data Ctx = Empty | Push Ctx

data SameLen (g :: Ctx) where
  SameLenNil :: SameLen 'Empty
  SameLenCons :: SameLen g -> SameLen ('Push g)

sameLen :: foreach (g :: Ctx) -> SameLen g
sameLen Empty = SameLenNil
sameLen (Push g) = SameLenCons (sameLen g)

missing :: foreach (g :: Ctx) -> Bool
missing g =
  let h = Push g
  in case sameLen h of
    SameLenCons _ ->
      let h = g
      in case sameLen h of
        SameLenCons _ -> True

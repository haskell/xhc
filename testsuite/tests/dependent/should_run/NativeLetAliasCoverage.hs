{-# LANGUAGE DependentTypes #-}
module Main where

data Ctx = Empty | Push Ctx

data SameLen (g :: Ctx) where
  SameLenNil :: SameLen 'Empty
  SameLenCons :: SameLen g -> SameLen ('Push g)

sameLen :: foreach (g :: Ctx) -> SameLen g
sameLen Empty = SameLenNil
sameLen (Push g) = SameLenCons (sameLen g)

check :: foreach (g :: Ctx) -> Maybe (SameLen g)
check g = Just (sameLen g)

{-# NOINLINE probe #-}
probe :: foreach (g :: Ctx) -> Bool
probe g =
  let h = Push g
  in case check h of
    Nothing -> False
    Just sl -> case sl of
      SameLenCons _ -> True

shadowed :: foreach (g :: Ctx) -> Bool
shadowed g =
  let h = Empty
  in case check h of
    Nothing -> False
    Just SameLenNil ->
      let h = Push g
      in case check h of
        Nothing -> False
        Just (SameLenCons _) -> True

main :: IO ()
main = do
  let partial :: Ctx
      partial = error "discarded retained child"
  print (probe Empty, shadowed Empty, probe partial)

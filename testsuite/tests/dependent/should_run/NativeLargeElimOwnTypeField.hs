{-# LANGUAGE DependentTypes #-}
module Main where

import Data.Kind (Type)
import GHC.Tuple (Unit)

fT :: Type -> Type
fT a = type a

-- fT D reduces to D, so this is data D = Nop D | Done.
data D = Nop (fT D) | Done

-- The same in a mutual group, under Maybe, and in GADT syntax.
data E = E (Maybe (fT F)) | EDone
data F where
  F :: fT E -> F

depth :: D -> Int
depth Done = 0
depth (Nop d) = 1 + depth d

depthE :: E -> Int
depthE EDone = 0
depthE (E Nothing) = 1
depthE (E (Just (F e))) = 1 + depthE e

main :: IO Unit
main = print (depth (Nop (Nop Done)), depthE (E (Just (F (E Nothing)))))

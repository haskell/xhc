{-# LANGUAGE DataKinds, DependentTypes, GADTs, ScopedTypeVariables #-}
module LargeElimLocals where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))

whereProof :: Int :~: Int
whereProof = pf
  where
    result :: Bool -> Type
    result True = Int
    result False = Bool
    pf :: result True :~: Int
    pf = Refl

letProof :: Bool :~: Bool
letProof =
  let result :: Bool -> Type
      result True = Int
      result False = Bool
      pf :: result False :~: Bool
      pf = Refl
  in pf

shadowing :: Bool :~: Bool
shadowing =
  let result :: Bool -> Type
      result True = Int
      result False = Bool
      next :: Int :~: Int
      next = Refl :: result True :~: Int
  in let result :: Bool -> Type
         result True = Bool
         result False = Int
     in case next of Refl -> (Refl :: result True :~: Bool)

chooseType :: Bool -> Type
chooseType True = Int
chooseType False = Bool

callsTopLevel :: Bool :~: Bool
callsTopLevel = pf
  where
    result :: Bool -> Type
    result bit = chooseType bit
    pf :: result False :~: Bool
    pf = Refl

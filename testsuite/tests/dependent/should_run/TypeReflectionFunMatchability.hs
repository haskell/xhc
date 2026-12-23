{-# LANGUAGE Haskell2010, GADTs, TypeApplications #-}
module Main (main) where

import Data.Dynamic (dynApply, fromDynamic, toDyn)
import Data.Kind (Type)
import Data.Typeable (funResultTy, mkFunTy)
import Type.Reflection

-- Stock Fun matches unrestricted unmatchable (U) function arrows and allows
-- direct application without Fun' or importing U.
applyIntBool :: TypeRep fn -> fn -> Maybe Bool
applyIntBool (Fun domain range) f
  | Just HRefl <- eqTypeRep domain (typeRep @Int)
  , Just HRefl <- eqTypeRep range (typeRep @Bool)
  = Just (f 7)
applyIntBool _ _ = Nothing

-- Unannotated Fun builder constructs a U/Many arrow unambiguously.
builtIntBool :: SomeTypeRep
builtIntBool = SomeTypeRep (Fun (typeRep @Int) (typeRep @Bool))

-- Fun does not match constructor kind arrows (M); Fun' matches both U and M.
funMatches :: TypeRep a -> Bool
funMatches (Fun _ _) = True
funMatches _         = False

funPrimeParts :: TypeRep a -> [SomeTypeRep]
funPrimeParts (Fun' _ domain range) = [SomeTypeRep domain, SomeTypeRep range]
funPrimeParts _                     = []

main :: IO ()
main = do
  let f :: Int -> Bool
      f = (> 3)
      ordinary = typeRep @(Int -> Bool)
      kindRep  = typeRepKind (typeRep @Maybe)
      typePart = SomeTypeRep (typeRep @Type)
  print (applyIntBool ordinary f)
  print (applyIntBool (typeRep @(Bool -> Bool)) id)
  print (builtIntBool == SomeTypeRep ordinary)
  print (funMatches ordinary, funMatches kindRep)
  print (funPrimeParts ordinary == [SomeTypeRep (typeRep @Int), SomeTypeRep (typeRep @Bool)])
  print (funPrimeParts kindRep == [typePart, typePart])
  print (dynApply (toDyn f) (toDyn (7 :: Int)) >>= fromDynamic @Bool)
  print (funResultTy (SomeTypeRep ordinary) (SomeTypeRep (typeRep @Int)) == Just (SomeTypeRep (typeRep @Bool)))
  print (funResultTy (SomeTypeRep kindRep) typePart == Just typePart)
  print (mkFunTy (SomeTypeRep (typeRep @Int)) (SomeTypeRep (typeRep @Bool)) == SomeTypeRep ordinary)

{-# LANGUAGE DependentTypes, ListTuplePuns, LinearTypes, TypeFamilies #-}
module NativeIndexedFinMissingAndMatrix where
import Data.Proxy (Proxy(..))
import Data.Type.Equality ((:~:)(Refl))
import NativeIndexedFinGate
import PackedVecLibrary (Nat(..), Vec(..), sourceLength)
import ParameterizedIndexLibrary (Fin(..), indexGeneric)

data TwoPositions a b where
    Positions :: foreach (xs :: [a]) -> Fin (sourceLength xs) %1
              -> foreach (ys :: [b]) -> Fin (sourceLength ys) %1 -> TwoPositions a b

wrongBound :: TwoPositions a a %1 -> (a, a)
wrongBound (Positions xs@(_ : _) i ys@(_ : _) j) = (indexGeneric xs j, indexGeneric ys i)
wrongBound (Positions [] i _ _) = case i of {}
wrongBound (Positions (_ : _) _ [] j) = case j of {}

wrongMatrix :: forall a b. foreach (xs :: [a]) -> foreach (ys :: [b])
            -> (sourceLength xs ~ sourceLength ys) => Vec (a, b) (sourceLength xs)
wrongMatrix [] [] = VNil
wrongMatrix (_ : _) (_ : _) = VNil

discardLin :: forall a. foreach (xs :: [a]) -> Fin (sourceLength xs) %1 -> (a -> a) %1 -> a
discardLin (x : _) FZ _ = x
discardLin (_ : rest) (FS i) k = discardLin rest i k

dupLin :: forall a. foreach (xs :: [a]) -> Fin (sourceLength xs) %1 -> (a -> a) %1 -> a
dupLin (x : _) FZ k = k (k x)
dupLin (_ : rest) (FS i) k = dupLin rest i k

diffPred :: forall n. foreach (p :: Fin n) -> foreach (q :: Fin n) -> 'FS q :~: 'FS p
diffPred _ _ = Refl

remember :: foreach (xs :: [Int]) -> Proxy xs
remember _ = Proxy
sameContents :: foreach (xs :: [Int]) -> foreach (ys :: [Int]) -> (xs ~ ys) => Bool
sameContents _ _ = True
escapeField = let element = 1 :: Int in remember [element]
diffFields = let left = 1 :: Int; right = 2 :: Int in sameContents [left] [right]

{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies #-}
-- Nested type-level case patterns on promoted constructors with retained fields.
module Main where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (..))

data Nat = Z | S Nat

data Vec (n :: Nat) (a :: Type) where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

data Box where
  MkBox :: foreach (n :: Nat) -> Vec n Int -> Box

data Box2 where
  EmptyBox :: Box2
  MkBox2   :: foreach (n :: Nat) -> Vec n Int -> Box2

-- 1. Nested pattern on a retained constructor in a closed type family.
type family Classify (m :: Maybe Box) :: Type where
  Classify m = case m of
    Just (MkBox Z _) -> Int
    _                -> Char

p1 :: Classify (Just (MkBox Z VNil)) :~: Int
p1 = Refl

p2 :: Classify (Just (MkBox (S Z) (VCons (1 :: Int) VNil))) :~: Char
p2 = Refl

p3 :: Classify Nothing :~: Char
p3 = Refl

-- 2. Nested pattern inspecting both the retained field and the later dependent field.
type family DeepClassify (m :: Maybe Box) :: Type where
  DeepClassify m = case m of
    Just (MkBox Z VNil)             -> Int
    Just (MkBox (S Z) (VCons _ VNil)) -> Bool
    _                               -> Char

d1 :: DeepClassify (Just (MkBox Z VNil)) :~: Int
d1 = Refl

d2 :: DeepClassify (Just (MkBox (S Z) (VCons (7 :: Int) VNil))) :~: Bool
d2 = Refl

d3 :: DeepClassify (Just (MkBox (S (S Z)) (VCons (1 :: Int) (VCons (2 :: Int) VNil)))) :~: Char
d3 = Refl

-- 3. Inline type case in a value signature on a multi-constructor retained datatype.
pickVal :: forall (m :: Maybe Box2).
           (case m of { Just (MkBox2 Z _) -> Int; _ -> Char }) -> String
pickVal _ = "matched"

v1 :: Int
v1 = (42 :: case (Just (MkBox2 Z VNil)) of { Just (MkBox2 Z _) -> Int; _ -> Char })

v2 :: Char
v2 = ('x' :: case (Just EmptyBox) of { Just (MkBox2 Z _) -> Int; _ -> Char })

main :: IO ()
main = case (p1, p2, p3, d1, d2, d3) of
  (Refl, Refl, Refl, Refl, Refl, Refl) -> do
    print v1
    putChar v2
    putChar '\n'
    putStrLn (pickVal @(Just (MkBox2 Z VNil)) 1)
    putStrLn (pickVal @(Just EmptyBox) 'a')
    putStrLn (pickVal @Nothing 'b')

{-# LANGUAGE DependentTypes #-}
module Main where

import Data.Kind (Type)
import GHC.Exists
import GHC.Tuple (Tuple2, Unit)
import GHC.Types (List)

-- Implicit opening of qualified pairs (C /\ t) in applications, case
-- expressions, function equations, lexical let bindings, and nested patterns.

mkShow :: Bool -> exists a. Show a /\ a
mkShow True  = (1 :: Int)
mkShow False = "hi"

showIt :: (exists a. Show a /\ a) -> String
showIt x = show x

renderBare :: (Show a /\ a) -> String
renderBare p = show p

mkEq :: Bool -> exists a. Eq a /\ a
mkEq True  = (7 :: Int)
mkEq False = "eq"

sameEx :: (exists a. Eq a /\ a) -> Bool
sameEx p = p == p

sameBare :: (Eq a /\ a) -> Bool
sameBare p = p == p

data Nat = Z | S Nat

type Vec :: Nat -> Type -> Type
data Vec n a where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

class Known (n :: Nat) where
  count :: Vec n a -> Int
instance Known Z where
  count _ = 0
instance Known n => Known (S n) where
  count (VCons _ xs) = 1 + count xs

toVec :: List a -> exists n. Known n /\ Vec n a
toVec []       = VNil
toVec (x : xs) = VCons x (toVec xs)

knownLength :: (exists n. Known n /\ Vec n a) -> Int
knownLength v = count v

caseVec :: (exists n. Known n /\ Vec n Int) -> Int
caseVec v = case v of
  VNil          -> 0
  v'@(VCons x _) -> x + count v'

mkExPair :: Bool -> exists a. Show a /\ Tuple2 a a
mkExPair True  = (1 :: Int, 2 :: Int)
mkExPair False = ("a", "b")

mkBarePair :: Show Int /\ Tuple2 Int Int
mkBarePair = (3 :: Int, 4 :: Int)

caseExPair :: (exists a. Show a /\ Tuple2 a a) -> String
caseExPair p = case p of
  (x, y) -> show x ++ ":" ++ show y

caseBarePair :: (Show a /\ Tuple2 a a) -> String
caseBarePair p = case p of
  (x, y) -> show x ++ "/" ++ show y

explicitCaseEx :: (exists a. Show a /\ a) -> String
explicitCaseEx p = case p of
  MkCPair x -> show x

explicitCaseBare :: (Show a /\ a) -> String
explicitCaseBare p = case p of
  MkCPair x -> show x

funExPair :: (exists a. Show a /\ Tuple2 a a) -> String
funExPair (x, y) = show x ++ "+" ++ show y

funBarePair :: (Show a /\ Tuple2 a a) -> String
funBarePair (x, y) = show x ++ "-" ++ show y

nestedEx :: Maybe (exists a. Show a /\ Tuple2 a a) -> String
nestedEx Nothing       = "none"
nestedEx (Just (x, y)) = show x ++ "," ++ show y

nestedBare :: Maybe (Show a /\ Tuple2 a a) -> String
nestedBare Nothing       = "none"
nestedBare (Just (x, y)) = show x ++ ";" ++ show y

letExPair :: (exists a. Show a /\ Tuple2 a a) -> String
letExPair p = let (x, y) = p in show x ++ "=" ++ show y

letBarePair :: (Show a /\ Tuple2 a a) -> String
letBarePair p = let (x, y) = p in show x ++ "~" ++ show y

letSingle :: (exists a. Show a /\ List a) -> String
letSingle p = let [x] = p in show x

letFirst :: (Show a /\ List (Maybe a)) -> String
letFirst p = let Just x : _ = p in show x

mkQualHead :: Show Int /\ (Int -> String)
mkQualHead = show

callQualHead :: (Show a /\ (a -> String)) -> a -> String
callQualHead f x = f x

keepWithEvidence :: (exists a. Show a /\ a) -> String
keepWithEvidence p = withEvidence p show

mkPoly :: Show a => a -> exists b. Show b /\ b
mkPoly x = x

showPolyNested :: (exists a. Show a /\ a) -> String
showPolyNested x = show (mkPoly x)

showPolyNestedQL :: (exists a. Show a /\ a) -> String
showPolyNestedQL x = show $ mkPoly x

eqMaybeEx :: (exists a. Eq a /\ a) -> Bool
eqMaybeEx p = Just p == Just p

eqListEx :: (exists a. Eq a /\ a) -> Bool
eqListEx p = [p] == [p]

showFirst :: Show a => Tuple2 a b -> String
showFirst (x, _) = show x

lazyExConst :: Int
lazyExConst = const 1 (error "must not force exists" :: exists a. Show a /\ a)

lazyBareConst :: Int
lazyBareConst = const 2 (error "must not force bare" :: Show Int /\ Int)

main :: IO Unit
main = do
  putStrLn (showIt (mkShow True))
  putStrLn (show (mkShow False))
  putStrLn (show $ mkShow True)
  putStrLn (show (id (mkShow False)))
  putStrLn (renderBare ((9 :: Int) :: Show Int /\ Int))
  print (sameEx (mkEq True))
  print (sameEx (mkEq False))
  print (sameBare ((5 :: Int) :: Eq Int /\ Int))
  print (knownLength (toVec "abcd"))
  print (caseVec (toVec [10, 20, 30]))
  putStrLn (caseExPair (mkExPair True))
  putStrLn (caseBarePair mkBarePair)
  putStrLn (explicitCaseEx (mkShow True))
  putStrLn (explicitCaseBare ((8 :: Int) :: Show Int /\ Int))
  putStrLn (funExPair (mkExPair False))
  putStrLn (funBarePair mkBarePair)
  putStrLn (nestedEx (Just (mkExPair True)))
  putStrLn (nestedBare (Just mkBarePair))
  putStrLn (letExPair (mkExPair True))
  putStrLn (letBarePair mkBarePair)
  putStrLn (letSingle [True])
  putStrLn (letFirst [Just False, error "unused element forced"])
  putStrLn (callQualHead mkQualHead 42)
  putStrLn (mkQualHead 42)
  putStrLn $ mkQualHead 42
  putStrLn (showPolyNested (mkShow True))
  putStrLn (showPolyNestedQL (mkShow False))
  putStrLn (show (Just (mkShow True)))
  putStrLn (show $ Just (mkShow False))
  print (eqMaybeEx (mkEq True))
  print (eqListEx (mkEq False))
  putStrLn (show (mkShow True, 1 :: Int))
  putStrLn (show [mkShow True])
  putStrLn (showFirst (3 :: Int, error "must not force tuple field" :: exists a. Show a /\ a))
  putStrLn (keepWithEvidence (mkShow False))
  print lazyExConst
  print lazyBareConst

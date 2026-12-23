{-# LANGUAGE DependentTypes, LinearTypes, ScopedTypeVariables, ViewPatterns #-}
module Main where

import GHC.Exists
import GHC.Tuple (Tuple2, Unit)
import NativeExistsTierBProv

-- Nullary checked unpacking (bare variable and parenthesised variable).
getStr :: (Show a /\ String) -> String
getStr p = p

getStrPar :: (Show a /\ String) -> String
getStrPar p = (p)

getIntBare :: (Show a /\ Int) -> Int
getIntBare p = p

getIntEx :: (exists a. Show a /\ Int) -> Int
getIntEx p = p

mkIntEx :: exists a. Show a /\ Int
mkIntEx = Pack @(exists a. Show a /\ Int) @Bool ((12 :: Int) :: Show Bool /\ Int)

-- Linear qualified-pair unpacking (must desugar as a single Case for Core Lint).
linUse :: (Show a /\ Int) %1 -> Int
linUse p = p

linApp :: (Int %1 -> Int) -> (Show a /\ Int) %1 -> Int
linApp f p = f p

-- Local per-element opening in tuples, conditions, and direct case scrutinees.
sameInTuple :: (exists a. (Show a, Eq a) /\ a) -> Tuple2 Bool String
sameInTuple p = (p == p, show p)

useIfCond :: (Show a /\ Bool) -> String
useIfCond p = if p then "yes" else "no"

useCaseLit :: (Show a /\ Int) -> a -> String
useCaseLit p x = case p of
  0 -> "zero"
  n -> show n ++ ":" ++ show x

-- ViewPatterns in a let PatBind must not hoist unpacks above the let.
letViewPat :: (Show a /\ Int) -> (exists b. Show b /\ b) -> String
letViewPat q p =
  let (x :: exists b. Show b /\ b, (const (show x) -> s)) = (p, q + (1 :: Int))
  in s

-- Scoping & laziness checks: dead qualified pairs never hijack instances or
-- force unused subexpressions across let, tuple, list, if, or case.
boomLet :: (Show Int /\ Int) -> String
boomLet p = let n = p + (1 :: Int) in show (3 :: Int)

boomTup :: (Show Int /\ Int) -> String
boomTup p = fst (show (3 :: Int), p + (1 :: Int))

boomList :: (Show Int /\ Int) -> String
boomList p = head [show (3 :: Int), show (p + (1 :: Int))]

boomIf :: (Show Int /\ Bool) -> String
boomIf p = if (False && p) then "y" else show (3 :: Int)

boomCase :: (Show Int /\ Int) -> String
boomCase p = case const (0 :: Int) (p + (1 :: Int)) of
  0 -> show (3 :: Int)
  _ -> ""

lazyShadow :: (Show Int /\ Int) -> String
lazyShadow _ = show (3 :: Int)

lazyArg :: String -> Int
lazyArg _ = 99

unbox :: Box -> String
unbox (MkBox x) = show x

mkBoth :: Bool -> exists a. (Show a, Eq a) /\ a
mkBoth True  = (5 :: Int)
mkBoth False = "bb"

main :: IO Unit
main = do
  -- Cross-module multi-binder, interleaved, chained, and list existentials.
  putStrLn (show (mkMulti True))
  putStrLn (show (mkMulti False))
  putStrLn (show (mkInterleaved True))
  putStrLn (show (mkInterleavedInf False))
  putStrLn (let p = mkChained True in if p == p then show p else "bad")
  putStrLn (show (mkExList True))
  putStrLn (show (mkExList False))
  -- Existential lambdas (including interleaved exists + /\).
  putStrLn (snd (mkExLamCall 41))
  putStrLn (case mkInterleavedLam 7 of (a, b, s) -> show a ++ "," ++ show b ++ "," ++ s)
  -- foreach + exists, GADT holding exists, higher-order caller, forall+exists sig.
  putStrLn (show (mkForEachEx True))
  putStrLn (show (mkForEachEx False))
  putStrLn (unbox (MkBox (99 :: Int)))
  putStrLn (applyShow show (mkForEachEx False))
  putStrLn (showWithExtra (1 :: Int, True))
  -- Nullary checked unpacking and linear qualified-pair unpacking.
  putStrLn (getStr ("ok" :: Show Int /\ String))
  putStrLn (getStrPar ("par" :: Show Int /\ String))
  print (getIntBare ((11 :: Int) :: Show Bool /\ Int))
  print (getIntEx mkIntEx)
  print (linUse ((13 :: Int) :: Show Bool /\ Int))
  print (linApp (\n -> n) ((14 :: Int) :: Show Bool /\ Int))
  -- Local opening in tuples, if condition, and direct case scrutinee.
  print (sameInTuple (mkBoth True))
  putStrLn (useIfCond (True :: Show Char /\ Bool))
  putStrLn (useCaseLit ((8 :: Int) :: Show Char /\ Int) 'e')
  putStrLn (letViewPat ((2 :: Int) :: Show Char /\ Int) (mkForEachEx True))
  -- do-notation bind.
  x <- getShowable True
  putStrLn (show x)
  -- Laziness & non-hijacking preservation across let, tuple, list, if, case.
  putStrLn (boomLet (error "boom-let-given" :: Show Int /\ Int))
  putStrLn (boomTup (error "boom-tup-given" :: Show Int /\ Int))
  putStrLn (boomList (error "boom-list-given" :: Show Int /\ Int))
  putStrLn (boomIf (error "boom-if-given" :: Show Int /\ Bool))
  putStrLn (boomCase (error "boom-case-given" :: Show Int /\ Int))
  print (fst (1 :: Int, show (error "boom-tup" :: Show Int /\ Int)))
  putStrLn (head ["ok", show (error "boom-list" :: Show Int /\ Int)])
  putStrLn (let n = (error "boom-let" :: Show Int /\ Int) + (1 :: Int) in "lazy-let")
  putStrLn (if False then show (error "boom-if" :: Show Int /\ Int) else "lazy-if")
  putStrLn (lazyShadow (error "boom-unused" :: Show Int /\ Int))
  print (lazyArg (show (error "boom-arg" :: Show Int /\ Int)))

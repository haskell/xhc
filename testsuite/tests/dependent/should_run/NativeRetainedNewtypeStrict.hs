{-# LANGUAGE BangPatterns, DependentTypes, Strict, NoStrictData #-}
module Main where

import Control.Exception (SomeException, displayException, evaluate, try)
import Data.Kind (Type)
import Data.List (isInfixOf)
import Data.Type.Equality ((:~:)(Refl))

data Nat = Zero | Succ Nat
data Choice = A | B
newtype Flag = Flag Bool
data Pair = Pair Flag Choice

type Shell :: Nat -> Type
data Shell n where
  Box :: Pair -> Shell (Succ n)
  Single :: Flag -> Shell (Succ n)
  End :: Shell (Succ n)

ordinary :: Pair -> Bool
ordinary (Pair (Flag _) A) = True
ordinary (Pair (Flag _) B) = False

sourceStrict :: Flag -> Bool
sourceStrict (Flag _) = True

sourceLazy :: Flag -> Bool
sourceLazy ~(Flag _) = True

plain :: foreach (n :: Nat) (s :: Shell (Succ n)) -> s :~: s
plain _ (Box (Pair (Flag _) A)) = Refl
plain _ (Box (Pair (Flag _) B)) = Refl
plain _ (Single (Flag _)) = Refl
plain _ End = Refl

banged :: foreach (n :: Nat) (s :: Shell (Succ n)) -> s :~: s
banged _ (Box (Pair (Flag !_) A)) = Refl
banged _ (Box (Pair (Flag _) B)) = Refl
banged _ (Single !(Flag _)) = Refl
banged _ End = Refl

rhsCase :: foreach (n :: Nat) (s :: Shell (Succ n)) -> s :~: s
rhsCase _ (Box (Pair (Flag _) A)) =
  case (error "rhs-bottom" :: Flag) of
    Flag _ -> Refl
rhsCase _ (Box (Pair (Flag _) B)) = Refl
rhsCase _ (Single (Flag _)) = Refl
rhsCase _ End = Refl

observe :: String -> a -> IO ()
observe tag ~value = do
  result <- try (evaluate (value `seq` ())) :: IO (Either SomeException ())
  case result of
    Right () -> putStrLn (tag ++ " returned")
    Left err -> case filter (`isInfixOf` displayException err) ["flag-bottom", "shell-bottom", "rhs-bottom"] of
      [label] -> putStrLn (tag ++ " " ++ label)
      _ -> fail (tag ++ ": " ++ displayException err)

main :: IO ()
main = do
  let ~flag = Flag (error "flag-bottom")
      ~a = Pair flag A
      ~b = Pair flag B
      boxA, boxB, single, shellBottom :: Shell (Succ Zero)
      ~boxA = Box a
      ~boxB = Box b
      ~single = Single flag
      ~shellBottom = error "shell-bottom"
  observe "ordinary A" (ordinary a)
  observe "ordinary B" (ordinary b)
  observe "outer Strict" (sourceStrict flag)
  observe "outer lazy" (sourceLazy flag)
  observe "plain A" (plain Zero boxA)
  observe "plain B" (plain Zero boxB)
  observe "plain last column" (plain Zero single)
  observe "plain outer bottom" (plain Zero shellBottom)
  observe "banged A" (banged Zero boxA)
  observe "banged B" (banged Zero boxB)
  observe "banged last column" (banged Zero single)
  observe "written RHS case" (rhsCase Zero boxA)
  observe "unaffected End" (plain Zero End)

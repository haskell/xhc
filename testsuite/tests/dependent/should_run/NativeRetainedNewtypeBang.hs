{-# LANGUAGE BangPatterns, DependentTypes #-}
module Main where

import Control.Exception (SomeException, displayException, evaluate, try)
import Data.Kind (Type)
import Data.List (isInfixOf)
import Data.Type.Equality ((:~:)(Refl))

data Nat = Zero | Succ Nat
data Scope = Bounds Nat Nat
data Choice = A | B

newtype Flag = Flag Bool
data Pair = Pair Flag Choice
newtype WrappedPair = WrappedPair Pair

type Shell :: Scope -> Type
data Shell s where
  Box :: Pair -> Shell (Bounds d n)
  Wrap :: WrappedPair -> Shell (Bounds d n)
  End :: Shell (Bounds d n)

ordinaryPlain :: Pair -> Bool
ordinaryPlain (Pair (Flag _) _) = True

ordinaryInner :: Pair -> Bool
ordinaryInner (Pair (Flag !_) A) = True
ordinaryInner (Pair (Flag _) B) = False

ordinaryOuter :: Pair -> Bool
ordinaryOuter (Pair !(Flag _) A) = True
ordinaryOuter (Pair (Flag _) B) = False

plain :: foreach (d :: Nat) (s :: Shell (Bounds (Succ d) Zero)) -> Bool -> s :~: s
plain _ (Box (Pair (Flag _) A)) _ = Refl
plain _ (Box (Pair (Flag _) B)) _ = Refl
plain _ (Wrap (WrappedPair _)) _ = Refl
plain _ End _ = Refl

inner :: foreach (d :: Nat) (s :: Shell (Bounds (Succ d) Zero)) -> Bool -> s :~: s
inner _ (Box (Pair (Flag !_) A)) _ = Refl
inner _ (Box (Pair (Flag _) B)) _ = Refl
inner _ (Wrap (WrappedPair (Pair (Flag !_) A))) _ = Refl
inner _ (Wrap (WrappedPair (Pair (Flag _) B))) _ = Refl
inner _ End _ = Refl

outer :: foreach (d :: Nat) (s :: Shell (Bounds (Succ d) Zero)) -> Bool -> s :~: s
outer _ (Box (Pair !(Flag _) A)) _ = Refl
outer _ (Box (Pair (Flag _) B)) _ = Refl
outer _ (Wrap (WrappedPair (Pair !(Flag _) A))) _ = Refl
outer _ (Wrap (WrappedPair (Pair (Flag _) B))) _ = Refl
outer _ End _ = Refl

observe :: String -> a -> IO ()
observe tag value = do
  result <- try (evaluate (value `seq` ())) :: IO (Either SomeException ())
  case result of
    Right () -> putStrLn (tag ++ " returned")
    Left err
      | "flag-bottom" `isInfixOf` displayException err -> putStrLn (tag ++ " flag")
      | otherwise -> fail (tag ++ ": " ++ displayException err)

main :: IO ()
main = do
  let flag = error "flag-bottom" :: Bool
      a = Pair (Flag flag) A
      b = Pair (Flag flag) B
      boxA, boxB, wrapA, wrapB, wrapBottom, good :: Shell (Bounds (Succ Zero) Zero)
      boxA = Box a
      boxB = Box b
      wrapA = Wrap (WrappedPair a)
      wrapB = Wrap (WrappedPair b)
      wrapBottom = Wrap (WrappedPair (error "outer-bottom"))
      good = Box (Pair (Flag True) A)
  observe "ordinary plain" (ordinaryPlain a)
  observe "ordinary inner A" (ordinaryInner a)
  observe "ordinary inner B" (ordinaryInner b)
  observe "ordinary outer A" (ordinaryOuter a)
  observe "ordinary outer B" (ordinaryOuter b)
  observe "retained plain A" (plain Zero boxA False)
  observe "retained plain B" (plain Zero boxB False)
  observe "retained plain outer" (plain Zero wrapBottom False)
  observe "retained inner A" (inner Zero boxA False)
  observe "retained inner B" (inner Zero boxB False)
  observe "retained outer A" (outer Zero boxA False)
  observe "retained outer B" (outer Zero boxB False)
  observe "retained wrapped inner A" (inner Zero wrapA False)
  observe "retained wrapped inner B" (inner Zero wrapB False)
  observe "retained wrapped outer A" (outer Zero wrapA False)
  observe "retained wrapped outer B" (outer Zero wrapB False)
  observe "retained defined" (inner Zero good False)
  observe "retained end" (outer Zero End False)

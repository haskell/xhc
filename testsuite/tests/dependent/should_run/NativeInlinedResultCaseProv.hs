{-# LANGUAGE DependentTypes #-}
module NativeInlinedResultCaseProv
  ( Nat(..), Member(..), Choice(..), Payload(..), Package(..), seal (..),
    advance (..), ignorePackage (..), forcePackage (..), forceField (..) ) where

data Nat = Z | S Nat

data Member (x :: Nat) (xs :: [Nat]) where
  Here :: Member x (x : xs)
  There :: Member x xs -> Member x (y : xs)

data Choice (xs :: [Nat]) where
  First :: Bool -> Choice (x : xs)
  Next :: Choice xs -> Choice (x : xs)

data Payload = Bit Bool

data Package (xs :: [Nat]) where
  Box :: Member x xs -> Payload -> Package xs

seal :: Choice xs -> Package xs
seal (First b) = Box Here (Bit b)
seal (Next c) = advance (seal c)

advance :: Package xs -> Package (x : xs)
advance (Box p b) = Box (There p) b

ignorePackage :: Package xs -> Bool
ignorePackage _ = True

forcePackage :: Package xs -> Bool
forcePackage (Box _ _) = True

forceField :: Package xs -> Bool
forceField (Box _ (Bit _)) = True

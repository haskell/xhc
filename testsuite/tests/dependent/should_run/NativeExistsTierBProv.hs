{-# LANGUAGE DependentTypes #-}
module NativeExistsTierBProv
  ( mkMulti
  , mkInterleaved
  , mkInterleavedInf
  , mkChained
  , mkExList
  , mkExLamCall
  , mkInterleavedLam
  , mkForEachEx
  , Box(..)
  , applyShow
  , showWithExtra
  , getShowable
  , showAndReturn
  ) where

import Data.Kind (Type)
import GHC.Exists
import GHC.Tuple (Tuple2, Tuple3)
import GHC.Types (List)

mkMulti :: Bool -> exists a b. (Show a, Show b) /\ Tuple2 a b
mkMulti True  = (1 :: Int, True)
mkMulti False = ("m", 'z')

mkInterleaved :: Bool -> exists a. Show a /\ (exists b. Show b /\ Tuple2 a b)
mkInterleaved True  = (2 :: Int, "two")
mkInterleaved False = (False, 3 :: Int)

-- Unsigned binding inferring an interleaved existential/qualified-pair type.
mkInterleavedInf b = mkInterleaved b

mkChained :: Bool -> exists a. Show a /\ Eq a /\ a
mkChained True  = (7 :: Int)
mkChained False = "ch"

mkExList :: Bool -> exists a. Show a /\ List a
mkExList True  = [1 :: Int, 2, 3]
mkExList False = ["x", "y"]

mkExLamCall :: exists a. Show a /\ (Int -> Tuple2 a String)
mkExLamCall = \n -> (n + (1 :: Int), show n)

mkInterleavedLam :: exists a. Show a /\ (exists b. Show b /\ (Int -> Tuple3 a b String))
mkInterleavedLam = \n -> (n :: Int, True, show n)

mkForEachEx :: foreach (b :: Bool) -> exists a. Show a /\ a
mkForEachEx True  = (10 :: Int)
mkForEachEx False = "fe"

type Box :: Type
data Box where
  MkBox :: (exists a. Show a /\ a) -> Box

applyShow :: (forall a. Show a => a -> String) -> (exists b. Show b /\ b) -> String
applyShow f x = f x

showWithExtra :: forall b. Show b => (exists a. Show a /\ Tuple2 a b) -> String
showWithExtra (x, y) = show x ++ ":" ++ show y

getShowable :: Bool -> IO (exists a. Show a /\ a)
getShowable True  = pure (42 :: Int)
getShowable False = pure "io"

showAndReturn :: Show a => a -> Tuple2 String a
showAndReturn x = (show x, x)

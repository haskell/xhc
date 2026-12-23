{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module Main (main) where

import Data.IORef (newIORef, readIORef)
import Data.Proxy (Proxy(..))
import Data.Type.Equality ((:~:)(Refl))
import GHC.List (List)
import GHC.Tuple (Unit)
import NativePromotedListSugarTerms (observeComprehensions, observeSelected)

-- This is the public example, with no imports from the implementation.
type Selected = [b | b <- [False .. True], b]

onlyTrue :: Selected :~: [True]
onlyTrue = Refl

-- A failed constructor pattern contributes no element. The guard excludes
-- Just False and the result captures a variable from outside the generator.
type Pick (b :: Bool) (xs :: List (Maybe Bool)) = [b | Just selected <- xs, selected]

pickOne :: forall (b :: Bool). Proxy b -> Pick b [Nothing, Just False, Just True] :~: [b]
pickOne _ = Refl

-- The head is known. The tail stays an abstract argument to the same
-- comprehension, on both sides of the equality.
openTail :: forall (b :: Bool) (xs :: List (Maybe Bool)). Proxy b -> Proxy xs ->
            Pick b (Just True : xs) :~: (b : Pick b xs)
openTail _ _ = Refl

main :: IO Unit
main = case (onlyTrue, pickOne (Proxy @False)) of
  (Refl, Refl) -> do
    input <- newIORef [Nothing, Just False, Just True] >>= readIORef
    low <- newIORef False >>= readIORef
    print (observeComprehensions True input)
    print (observeSelected low)

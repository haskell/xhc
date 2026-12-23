{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module Main (main) where

import Data.IORef (newIORef, readIORef)
import Data.Type.Equality ((:~:)(Refl))
import GHC.List (List)
import GHC.Tuple (Tuple2, Unit)
import NativePromotedListSugarTerms (observeRanges)

-- Compare both range forms with their Enum methods and concrete results.
type Ascending = [False .. True]
type Descending = [True, False .. False]

ascending :: Tuple2 (Ascending :~: enumFromTo False True) (Ascending :~: [False,True])
ascending = (Refl, Refl)

descending :: Tuple2 (Descending :~: enumFromThenTo True False False)
                     (Descending :~: [True,False])
descending = (Refl, Refl)

empty :: [True .. False] :~: ([] :: List Bool)
empty = Refl

main :: IO Unit
main = case (ascending, descending, empty) of
  ((Refl, Refl), (Refl, Refl), Refl) -> do
    low <- newIORef False >>= readIORef
    print (observeRanges low)

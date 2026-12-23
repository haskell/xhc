{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, MultiParamTypeClasses, NoListTuplePuns #-}
module Main (main) where

import GHC.Tuple (Unit)
import GHC.Types (List)
import NativePromoteClassPolyProvider

data Wrap a = Wrap a

instance Size a => Size (Wrap a) where
  size (Wrap x) = S (size x)

data TagThree = TagThree

instance Measure TagThree Bool where
  measure _ = S Z

callList :: foreach (xs :: List Bool) -> Vec (size xs) Char -> Int
callList xs v = g xs v

callSingle :: foreach (b :: Bool) -> Vec (plus (size b) Z) Char -> Int
callSingle b v = g [b] v

main :: IO Unit
main = do
  print (g (Just True) ('a' :> VNil))
  print (g (Nothing :: Maybe Bool) VNil)
  print (g [True, False, True] ('a' :> 'b' :> VNil))
  print (g ([] :: List Bool) VNil)
  print (g (True, False) ('a' :> VNil))
  print (g (True, [True, False]) ('a' :> 'b' :> VNil))
  print (g [[True, False], [True]] ('a' :> 'b' :> VNil))
  print (callList [True, False] ('a' :> VNil))
  print (callSingle True ('a' :> VNil))
  print (callSingle False VNil)
  print (g (Wrap [True, False]) ('a' :> 'b' :> VNil))
  print (f @TagOne True ('a' :> VNil))
  print (f @TagTwo True ('a' :> 'b' :> VNil))
  print (f @TagOne False VNil)
  print (f @TagTwo False ('a' :> VNil))
  print (fInfer @TagOne True ('a' :> VNil))
  print (fInfer @TagTwo False ('a' :> VNil))
  print (f @TagOne [True, False, True] ('a' :> 'b' :> VNil))
  print (fSub @TagOne True ('a' :> VNil))
  print (wrapMulti @TagTwo True ('a' :> 'b' :> VNil))
  print (wrapSubMulti @TagOne True ('a' :> VNil))
  print (f @TagThree False ('z' :> VNil))

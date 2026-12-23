{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Main (main) where

import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (L)
import NatNativeBoxedList (appendRight)
import NativeNatSchema (AppendBits)

{-# NOINLINE openEquality #-}
openEquality :: forall (xs %L :: [Bool]). AppendBits xs '[] :~: xs
openEquality = appendRight @xs

main :: IO ()
main = case openEquality @('True ': 'False ': '[]) of Refl -> putStrLn "Refl"

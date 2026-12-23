{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Main (main) where

import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (L)
import Sample.BoxedTheorem (rightIdentity)
import Sample.Rows (Join, Length(..))
import System.Environment (getArgs)

{-# NOINLINE openEquality #-}
openEquality :: forall (n %L :: Length). Join n 'Start :~: n
openEquality = rightIdentity @n

main :: IO ()
main = do
  args <- getArgs
  let boxed = openEquality @('Next 'Start)
  case args of
    ["cold"] -> putStrLn (const "cold" boxed)
    _ -> putStrLn (boxed `seq` case boxed of Refl -> "Refl")

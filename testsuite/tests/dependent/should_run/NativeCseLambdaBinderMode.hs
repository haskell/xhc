{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, LogicalTypes, TypeApplications #-}
module Main (main, runtime, erased, programmatic, logical) where

import GHC.TerminationMode (L)

runtime :: Bool %L -> Bool
runtime b = True

erased :: forall (b %L :: Bool). Bool
erased = True

programmatic :: Bool -> Bool
programmatic _ = False

logical :: Bool %L -> Bool
logical b = False

main :: IO ()
main = print (runtime False, erased @True, programmatic True, logical False)

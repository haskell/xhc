{-# LANGUAGE DependentTypes #-}

-- Reads the verdicts of NativeTotalityIface back from its interface.
module NativeTotalityIfaceClient where

import NativeTotalityIface

twice :: Nat -> Nat
twice n = add n n

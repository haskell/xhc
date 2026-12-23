-- Without DependentTypes, GHC does not know the TERMINATING pragma, as in
-- stock GHC: it warns under -Wunrecognised-pragmas and ignores the pragma.
module TerminatingNoDependentTypes where

{-# TERMINATING spin #-}
spin :: Int -> Int
spin n = spin (n + 1)

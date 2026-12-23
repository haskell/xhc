{-# LANGUAGE CPP, DataKinds, DependentTypes, LogicalTypes, GADTs, ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications, TypeOperators #-}
module Main (main) where

import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (L)
import Sample.FiberTransport (transport)
import Sample.Rows (Join, Length(..), Row(..))

{-# NOINLINE equality #-}
equality :: forall (n %L :: Length). Join n 'Start :~: n
#ifdef UNJUSTIFIED
equality = Refl
#else
equality = transport @n @((:~:) (Join n 'Start)) Refl
#endif

{-# NOINLINE reindex #-}
reindex :: forall (n %L :: Length) a. Row (Join n 'Start) a -> Row n a
reindex xs = case equality @n of Refl -> xs

main :: IO ()
main = case reindex @('Next 'Start) (Cell (42 :: Int) End) of
    Cell value End -> print value

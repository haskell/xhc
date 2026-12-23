{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, RankNTypes, ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
module SystemDELogicalCallbacksProvider
  ( Nat(..), callback, partial, atZero, atLexical, atSuccessor, ignoreCallback, atProgrammatic
  ) where

import Data.Proxy (Proxy(..))
import GHC.TerminationMode (L, P)

data Nat = Z | S Nat

{-# NOINLINE callback #-}
callback :: forall (n %L :: Nat). Proxy n
callback = Proxy

{-# NOINLINE partial #-}
partial :: forall (n %L :: Nat). Proxy n
partial = error "callback demanded"

{-# NOINLINE atZero #-}
atZero :: (forall (n %L :: Nat). Proxy n) -> Proxy 'Z
atZero call = call @'Z

{-# NOINLINE atLexical #-}
atLexical :: forall (n %L :: Nat). (forall (m %L :: Nat). Proxy m) -> Proxy n
atLexical call = call @n

{-# NOINLINE atSuccessor #-}
atSuccessor :: forall (n %L :: Nat). Bool -> (forall (m %L :: Nat). Proxy m) -> Proxy ('S n)
atSuccessor _ call = atLexical @('S n) (call)

{-# NOINLINE ignoreCallback #-}
ignoreCallback :: (forall (n %L :: Nat). Proxy n) -> Bool
ignoreCallback _ = True

{-# NOINLINE atProgrammatic #-}
atProgrammatic :: (forall (n %P :: Nat). Proxy n) -> Proxy 'Z
atProgrammatic call = call @'Z

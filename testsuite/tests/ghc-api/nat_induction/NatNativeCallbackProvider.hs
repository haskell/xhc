{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, GADTs, RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables, TypeApplications, TypeOperators #-}
module Sample.CallbackProof (withProof) where

import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (L)
import Sample.Rows (Join, Length(..), Row)

{-# NOINLINE withProof #-}
withProof :: forall (n %L :: Length) a.
             (forall (m %L :: Length). Join m 'Start :~: m) ->
             Row (Join n 'Start) a -> Row n a
withProof proof row = case proof @n of Refl -> row

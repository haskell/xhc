{-# LANGUAGE DependentTypes, SizedTypes, ScopedTypeVariables, TypeApplications, AllowAmbiguousTypes #-}
module SizedAgda3026Fail where

import GHC.Size

needLt :: forall (i :: Size) (j :: Size). (i <# j) => ()
needLt = ()

needLe :: forall (i :: Size) (j :: Size). (i <=# j) => ()
needLe = ()

-- Agda #3026: strict ordering must remain irreflexive and well-founded.
badReflLt :: forall (i :: Size). ()
badReflLt = needLt @i @i

badUpLe :: forall (i :: Size). ()
badUpLe = needLe @(SizeUp i) @i

badLtZero :: forall (j :: Size). ()
badLtZero = needLt @j @Size0

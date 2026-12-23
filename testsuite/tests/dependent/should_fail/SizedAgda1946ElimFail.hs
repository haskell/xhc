{-# LANGUAGE DependentTypes, SizedTypes, ScopedTypeVariables, TypeApplications #-}
module SizedAgda1946ElimFail where

import GHC.Size

data Void

{-# COINDUCTIVE U #-}
data U (i :: Size) = MkU (Delayed i (\j -> U j))

-- Agda #1946 wall 2: even when U is coinductive, inductive subterm elimination
-- into Void must fail totality.
{-# TOTAL badElim #-}
badElim :: forall (i :: Size). U i -> Void
badElim (MkU d) = badElim @i (MkU d)

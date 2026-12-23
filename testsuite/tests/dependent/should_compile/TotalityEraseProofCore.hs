{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}

-- Check that -ferase-total-proofs erases proven-total proof calls and
-- cascading proof combinators in Core, while leaving calls with unknown
-- proof arguments intact.
module TotalityEraseProofCore
  ( useDirect
  , useCascade
  , keepUnknown
  ) where

import Data.Type.Equality ((:~:) (Refl))
import TotalityEraseProofCoreProv

{-# NOINLINE useDirect #-}
useDirect :: foreach (n :: Nat) -> Vec Int (plus n Z) -> Vec Int n
useDirect n v = case plusZeroR n of Refl -> v

{-# NOINLINE useCascade #-}
useCascade :: foreach (n :: Nat) -> Vec Int n -> Vec Int (plus n Z)
useCascade n v =
  let p = plusZeroR n
  in case symZeroR n p of Refl -> v

{-# NOINLINE keepUnknown #-}
keepUnknown :: (a :~: b) -> b :~: a
keepUnknown pf = symEq pf

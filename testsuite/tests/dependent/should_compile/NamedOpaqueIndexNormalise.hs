{-# LANGUAGE DependentTypes #-}
-- At -O1 the simplifier inlines withTrue. The types then contain the
-- imported top-level value opTrue as a runtime index, and improveSeq
-- normalises the type of the seq on 'a'.
-- See Note [Normalising retained runtime indices] in GHC.Core.FamInstEnv.
module NamedOpaqueIndexNormalise (check) where

import Data.Type.Equality ((:~:) (Refl))
import NamedOpaqueIndexNormaliseLib

check :: Integer -> Bool
check n = withTrue (\ @t m Refl eq ->
  case eq @'() of
    Refl ->
      let go :: Int -> El (ApplyH t '()) -> Bool
          go 0 a = a `seq` True
          go k a = a `seq` go (k - 1) (a + 1)
      in case m of
           Base (MkOp c) -> c && go 3 n)

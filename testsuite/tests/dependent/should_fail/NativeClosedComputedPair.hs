{-# LANGUAGE NoDependentTypes, ScopedTypeVariables #-}
module NativeClosedComputedPair (result, checkedProofs) where

import ComputedPairProof (proof, proofRight)
import qualified NativeClosedComputedPairAlias as A
import Numeric.Natural (Natural)
import qualified PairProjection as F

{-# RULES "pick/result" forall (p :: (Natural, Char)). F.pick p = 17 #-}

result :: Bool
result = A.consume A.value

checkedProofs :: Bool
checkedProofs = (proof, proofRight, A.aliasProof, A.aliasRightProof) `seq` True

-- The proofs of ComputedPairProof evaluate closed calls of F.pick. The
-- rule "pick/result" can rewrite F.pick in code that GHC inlines into this
-- module, so GHC refuses the uses of the proofs, also without DependentTypes.

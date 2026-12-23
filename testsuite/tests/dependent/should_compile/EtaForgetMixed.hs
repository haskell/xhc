{-# LANGUAGE DependentTypes, AllowAmbiguousTypes #-}
-- The eta family for S in EtaForgetA and the type lambda \x -> S x in
-- EtaForgetLambda have alpha-equivalent equations.
module EtaForgetMixed where

import Data.Type.Equality ((:~:) (..))
import EtaForgetBase
import EtaForgetA
import EtaForgetLambda

mixedNode :: NA :~: NL
mixedNode = Refl

mixedK :: forall (b :: Bool). KA b :~: KL b
mixedK = Refl

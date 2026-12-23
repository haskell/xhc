{-# LANGUAGE DependentTypes #-}
-- GHC makes the eta family of T before it knows the kind of T, and asks for it
-- again later. This must be an ordinary error, not a panic. See Note [Names of
-- synthesized families] in GHC.Tc.Gen.HsType.
module SynthNamesKindFail where

import Data.Kind (Type)
import Data.Proxy (Proxy)

f :: (Type -> Type) -> Bool -> Bool
f _ b = b

data T a = MkT (Proxy (f T True)) (Proxy (f (S a) True)) | N a
data S b a = MkS (Proxy (f T False)) (T a) (Proxy b) (Proxy (f (S b) True))

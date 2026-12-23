{-# LANGUAGE DependentTypes, LambdaCase, NoListTuplePuns #-}
module NativePromotedSugarOpen where

import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:)(Refl))
import qualified NativePromotedSugarOperator as Op

-- The right section captures the erased b from the enclosing signature.
openRight :: forall (b :: Bool). Proxy b -> ((Op.<||> b) False) :~: b
openRight _ = Refl

openLeft :: forall (b :: Bool). Proxy b -> ((False Op.<||>) b) :~: b
openLeft _ = Refl

-- The left section contains a tighter ordinary infix operator.
fixityCase :: ((False Op.<&&> True Op.<||>) True) :~: True
fixityCase = Refl

-- An open scrutinee is reduced only in the corresponding term alternative.
openCase :: foreach (b :: Bool) ->
            ((\case { True -> False; False -> True }) b) :~:
            (if b then False else True)
openCase True  = Refl
openCase False = Refl

{-# LANGUAGE DependentTypes #-}
-- The Char case tables of RetainedConFlatFields reduce in another module.
-- See Note [Retained constructors in character case results] in
-- GHC.Core.CharCase.
module RetainedConFlatFieldsClient where

import Data.Type.Equality ((:~:) (Refl))
import RetainedConFlatFields

clientFromCharB :: fromChar 'b' :~: MkR (S Z) False
clientFromCharB = Refl

clientFromCharDA :: fromCharD 'a' :~: MkD Z VNil
clientFromCharDA = Refl

clientFromCharDOther :: fromCharD 'q' :~: MkD (S Z) (VCons True VNil)
clientFromCharDOther = Refl

clientFromCharDPOther :: fromCharDP 'z' :~: MkDP (S Z) ('P False)
clientFromCharDPOther = Refl

clientFromCharWA :: fromCharW 'a' :~: 'W VNil
clientFromCharWA = Refl

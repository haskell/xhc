{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE NoListTuplePuns #-}

module GadtListLitBuildRuleFail (toTm (..), ok0) where

import Data.Type.Equality ((:~:) (Refl))
import GHC.Exts (build)
import GHC.List (List)

{-# RULES "evil/build" forall g. build g = [] #-}

data S = B

data G (s :: S) where
    G0 :: G B
    G2 :: G B -> G B -> G B

data T (s :: S) where
    TC :: List (T B) -> T B

toTm :: forall {s :: S}. G s -> T s
toTm G0 = TC []
toTm (G2 a b) = TC [toTm a, toTm b]

ok0 :: toTm G0 :~: TC []
ok0 = Refl

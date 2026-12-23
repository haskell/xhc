{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE NoListTuplePuns #-}

module GadtListLitO1Cert (S (..), G (..), T (..), toTm (..), toNested (..), ok0, ok2, okNested) where

import Data.Type.Equality ((:~:) (Refl))
import GHC.List (List)

data S = B

data G (s :: S) where
    G0 :: G B
    G2 :: G B -> G B -> G B

data T (s :: S) where
    TC :: List (T B) -> T B
    TN :: List (List (T B)) -> T B

toTm :: forall {s :: S}. G s -> T s
toTm G0 = TC []
toTm (G2 a b) = TC [toTm a, toTm b]

toNested :: forall {s :: S}. G s -> T s
toNested G0 = TN [[]]
toNested (G2 a b) = TN [[toNested a], [toNested a, toNested b]]

ok0 :: toTm G0 :~: TC []
ok0 = Refl

ok2 :: toTm (G2 G0 G0) :~: TC [TC [], TC []]
ok2 = Refl

okNested :: toNested (G2 G0 G0) :~: TN [[TN [[]]], [TN [[]], TN [[]]]]
okNested = Refl

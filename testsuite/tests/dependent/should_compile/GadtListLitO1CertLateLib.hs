{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE NoListTuplePuns #-}

module GadtListLitO1CertLateLib (S (..), G (..), T (..), toTm (..)) where

import GHC.List (List)

data S = B

data G (s :: S) where
    G0 :: G B
    G2 :: G B -> G B -> G B

data T (s :: S) where
    TC :: List (T B) -> T B

{-# INLINABLE toTm #-}
toTm :: forall {s :: S}. G s -> T s
toTm G0 = TC []
toTm (G2 a b) = TC [toTm a, toTm b]

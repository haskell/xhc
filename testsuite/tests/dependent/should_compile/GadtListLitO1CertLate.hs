{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE NoListTuplePuns #-}

module GadtListLitO1CertLate (ok0, ok2) where

import Data.Type.Equality ((:~:) (Refl))
import GadtListLitO1CertLateLib (G (..), T (..), toTm (..))

ok0 :: toTm G0 :~: TC []
ok0 = Refl

ok2 :: toTm (G2 G0 G0) :~: TC [TC [], TC []]
ok2 = Refl

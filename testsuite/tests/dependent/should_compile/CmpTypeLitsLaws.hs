{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}
module CmpTypeLitsLaws where

import Data.Type.Equality ((:~:)(..))
import GHC.TypeLits (CmpChar, CmpNat, CmpSymbol)

-- Antisymmetry for CmpNat
natAntisym :: (CmpNat a b ~ 'LT) => CmpNat b a :~: 'GT
natAntisym = Refl

natAntisymGT :: (CmpNat a b ~ 'GT) => CmpNat b a :~: 'LT
natAntisymGT = Refl

-- Transitivity for CmpNat
natTrans :: (CmpNat a b ~ 'LT, CmpNat b c ~ 'LT) => CmpNat a c :~: 'LT
natTrans = Refl

natTransGT :: (CmpNat a b ~ 'GT, CmpNat b c ~ 'GT) => CmpNat a c :~: 'GT
natTransGT = Refl

-- Combined antisymmetry and transitivity (3-step and mixed LT/GT)
natTrans3 :: (CmpNat a b ~ 'LT, CmpNat b c ~ 'LT, CmpNat c d ~ 'LT) => CmpNat a d :~: 'LT
natTrans3 = Refl

natTransAntisym :: (CmpNat a b ~ 'LT, CmpNat b c ~ 'LT) => CmpNat c a :~: 'GT
natTransAntisym = Refl

natTransMixed :: (CmpNat a b ~ 'LT, CmpNat c b ~ 'GT) => CmpNat a c :~: 'LT
natTransMixed = Refl

-- Antisymmetry and transitivity for CmpSymbol
symAntisym :: (CmpSymbol a b ~ 'LT) => CmpSymbol b a :~: 'GT
symAntisym = Refl

symAntisymGT :: (CmpSymbol a b ~ 'GT) => CmpSymbol b a :~: 'LT
symAntisymGT = Refl

symTrans :: (CmpSymbol a b ~ 'LT, CmpSymbol b c ~ 'LT) => CmpSymbol a c :~: 'LT
symTrans = Refl

symTransGT :: (CmpSymbol a b ~ 'GT, CmpSymbol b c ~ 'GT) => CmpSymbol a c :~: 'GT
symTransGT = Refl

-- Antisymmetry and transitivity for CmpChar
charAntisym :: (CmpChar a b ~ 'LT) => CmpChar b a :~: 'GT
charAntisym = Refl

charAntisymGT :: (CmpChar a b ~ 'GT) => CmpChar b a :~: 'LT
charAntisymGT = Refl

charTrans :: (CmpChar a b ~ 'LT, CmpChar b c ~ 'LT) => CmpChar a c :~: 'LT
charTrans = Refl

charTransGT :: (CmpChar a b ~ 'GT, CmpChar b c ~ 'GT) => CmpChar a c :~: 'GT
charTransGT = Refl

-- Strict cycle contradictions derive GT ~ LT cleanly without looping.
natCycle2 :: (CmpNat a b ~ 'LT, CmpNat b a ~ 'LT) => 'GT :~: 'LT
natCycle2 = Refl

natCycle3 :: (CmpNat a b ~ 'LT, CmpNat b c ~ 'LT, CmpNat c a ~ 'LT) => 'GT :~: 'LT
natCycle3 = Refl

symCycle2 :: (CmpSymbol a b ~ 'LT, CmpSymbol b a ~ 'LT) => 'GT :~: 'LT
symCycle2 = Refl

charCycle2 :: (CmpChar a b ~ 'LT, CmpChar b a ~ 'LT) => 'GT :~: 'LT
charCycle2 = Refl

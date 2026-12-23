{-# LANGUAGE DataKinds, DependentTypes, GADTs, LinearTypes, TemplateHaskell #-}
module Main where

import ThRetainedConQuoteLib

$(untypedDeclQuote)

unwrappedVal :: UnwrapFirst ('MkPair2 ('MkBox Int) Bool)
unwrappedVal = 99

main :: IO ()
main = do
  print $$(laterRetTyped Z Z TZ TZ)
  print $$(laterRetTyped Z (S Z) TZ TS)
  print $$(laterRetTyped (S Z) Z TS TZ)
  print $$(laterRetTyped (S Z) (S Z) TS TS)
  print $(laterRetUntyped Z (S Z) TZ TS)
  print $(laterRetUntyped (S Z) (S Z) TS TS)
  print $$(varGrpTyped Z TZ)
  print $$(varGrpTyped (S Z) TS)
  print $(varGrpUntyped Z TZ)
  print $(varGrpUntyped (S Z) TS)
  print $$(linGrp1Typed (S Z) True)
  print $$(linGrp1Typed (S (S Z)) False)
  print $$(linGrp2Typed (S Z) TS True)
  print $$(linGrp2Typed (S (S Z)) TS False)
  print $(linGrp2Untyped (S Z) TS True)
  print $(linGrp2Untyped (S (S Z)) TS False)
  print ($$conEqInTypedQuote (S (S Z)) (S Z))
  print (depAdd (S (S Z)) (S Z) (VCons 1 (VCons 2 VNil)) (VCons 3 VNil))
  print unwrappedVal

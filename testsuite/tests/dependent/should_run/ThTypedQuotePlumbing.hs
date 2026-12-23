{-# LANGUAGE DependentTypes, DataKinds, TemplateHaskell #-}
module Main where

import Data.Proxy (Proxy(..))
import ThTypedQuotePlumbingLib

type SplicedProd = $quotedProdType
type SplicedWild = $quotedProdWild

prodVal :: SplicedProd
prodVal = (7, True)

wildVal :: SplicedWild
wildVal = 9

main :: IO ()
main = do
  let three = S (S (S Z))
      two   = S (S Z)
  print ($$foreachTypedQuote three)
  print ($$depCaseInTypedQuote two)
  print (vlen (depCaseWithNameQuote three))
  print $$(depCaseWithTypedQuote Z TZ)
  print $$(depCaseWithTypedQuote (S Z) TS)
  print $(depCaseWithUntypedQuote Z TZ)
  print $(depCaseWithUntypedQuote (S Z) TS)
  print prodVal
  print wildVal
  print ($$quotedProdTypedCode == (Proxy :: Proxy Int))

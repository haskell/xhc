{-# LANGUAGE DependentTypes, DataKinds, TemplateHaskell #-}
module ThTypeLetProductQuoteFail where

import ThTypeLetProductQuoteFailLib

type BadSum = $badSumQuote
type BadArity = $badArityQuote
type BadWildKind = $badWildKindQuote

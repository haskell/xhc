{-# LANGUAGE DependentTypes, DataKinds, TemplateHaskell #-}
-- Invalid constructor patterns in quoted type lets must still be rejected
-- when spliced.
module ThTypeLetProductQuoteFailLib where

import Language.Haskell.TH

data Pair2 a b = MkPair2 a b

badSumQuote :: Q Type
badSumQuote = [t| let (Just a) = 'Just Int in a |]

badArityQuote :: Q Type
badArityQuote = [t| let (MkPair2 a) = 'MkPair2 Int Bool in a |]

badWildKindQuote :: Q Type
badWildKindQuote = [t| let (MkPair2 _ _) = 'True in Int |]

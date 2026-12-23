{-# LANGUAGE GADTs, PatternSynonyms, RequiredTypeArguments #-}
module PatSynVisForAllLateUnboundExFail where

data Box where
  MkBox :: forall a -> Int -> a -> Box

-- The late visible existential 'a' is not bound by the RHS pattern.
pattern BadLateEx :: Int -> forall a -> Int -> Box
pattern BadLateEx n a m <- MkBox Int n m

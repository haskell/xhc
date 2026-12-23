{-# LANGUAGE GADTs, PatternSynonyms, RequiredTypeArguments, TypeFamilies #-}
module PatSynVisForAllLateAmbiguous where

type family F a

data T b where
  MkT :: forall a -> Int -> a -> T (F a)

pattern Ambiguous :: Int -> forall a -> a -> T (F a)
pattern Ambiguous n a x = MkT a n x

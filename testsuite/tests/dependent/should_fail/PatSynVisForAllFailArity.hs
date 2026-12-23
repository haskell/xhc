{-# LANGUAGE GADTs #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RequiredTypeArguments #-}

module PatSynVisForAllFailArity where

data T a where
  MkT :: forall a -> a -> T a

pattern P :: forall a -> a -> T a
pattern P a x = MkT a x

-- Missing visible type argument in pattern use.
bad :: T Int -> Int
bad (P x) = x

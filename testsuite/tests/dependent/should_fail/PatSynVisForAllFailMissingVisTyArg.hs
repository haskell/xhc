{-# LANGUAGE GADTs #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RequiredTypeArguments #-}

module PatSynVisForAllFailMissingVisTyArg where

data T a where
  MkT :: forall a -> a -> T a

-- Missing visible type argument on the pattern synonym LHS.
pattern P :: forall a -> a -> T a
pattern P <- MkT _ _

{-# LANGUAGE GADTs #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RequiredTypeArguments #-}

module PatSynVisForAllFailRecord where

data T a where
  MkT :: forall a -> a -> T a

-- Record pattern synonym with a visible forall is rejected.
pattern P :: forall a -> a -> T a
pattern P { tyArg, valArg } = MkT tyArg valArg

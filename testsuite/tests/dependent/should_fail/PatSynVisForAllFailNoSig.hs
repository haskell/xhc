{-# LANGUAGE GADTs #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RequiredTypeArguments #-}

module PatSynVisForAllFailNoSig where

data T a where
  MkT :: forall a -> a -> T a

-- Missing type signature with a type argument on the LHS.
pattern P a x = MkT a x

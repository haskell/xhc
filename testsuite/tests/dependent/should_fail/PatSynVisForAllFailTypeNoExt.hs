{-# LANGUAGE GADTs #-}
{-# LANGUAGE NoExplicitNamespaces #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RequiredTypeArguments #-}
module PatSynVisForAllFailTypeNoExt where

data T a where
  MkT :: forall a -> a -> T a

-- (type a) on a pattern synonym LHS requires ExplicitNamespaces.
pattern P :: forall a -> a -> T a
pattern P (type a) x = MkT a x

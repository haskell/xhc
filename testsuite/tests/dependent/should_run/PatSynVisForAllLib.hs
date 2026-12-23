{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}

module PatSynVisForAllLib
  ( T(..)
  , data P
  , Box(..)
  , data PB
  , Some(..)
  , data Ex
  , data ExB
  , U(..)
  , data Q
  ) where

data T a where
  MkT :: forall a -> a -> T a

pattern P :: forall a -> a -> T a
pattern P a x = MkT a x

data Box a = MkBox a

pattern PB :: forall a -> a -> Box a
pattern PB a x = MkBox x

data Some where
  MkSome :: forall a -> Show a => a -> Some

pattern Ex :: forall. () => forall a -> Show a => a -> Some
pattern Ex a v = MkSome a v

pattern ExB :: forall. () => forall a -> Show a => a -> Some
pattern ExB a v <- MkSome a v where
  ExB b w = MkSome b w

data U a b where
  MkU :: forall a. forall b -> (a, b) -> U a b

pattern Q :: forall a. forall b -> (a, b) -> U a b
pattern Q b p = MkU b p

{-# LANGUAGE ClassMethodHeaders, ExplicitNamespaces, NamedWildCards #-}
module VisibleClassVarsWildcardsFail where

class Width a where
  width a :: Int

instance Width (Maybe a) where
  width (Maybe b) = 1

class WrongCon a where
  wrongCon a :: Int

instance WrongCon (Maybe a) where
  wrongCon (Either _ _) = 1

class WrongArg a where
  wrongArg a :: Int

instance WrongArg (Maybe Int) where
  wrongArg (type (Maybe Bool)) = 1

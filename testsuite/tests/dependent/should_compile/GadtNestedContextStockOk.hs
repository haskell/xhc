{-# LANGUAGE GADTs, RankNTypes, RequiredTypeArguments #-}
-- Constructor signatures that GHC accepts without DependentTypes: leading
-- foralls, curried contexts (#27424) and parentheses around the whole
-- signature (#27423). See Note [Nested contexts in constructor signatures
-- without DependentTypes] in GHC.Rename.Module.
module GadtNestedContextStockOk where

data T a where
  Plain :: a -> T a
  WithContext :: forall a. Show a => a -> T a
  TwoForalls :: forall a. forall b. b -> T a
  Visible :: forall a -> a -> T a
  Record :: Show a => { field :: a } -> T a
  Curried :: forall a. Show a => Eq a => a -> T a
  Parenthesized :: (forall a. Show a => Eq a => T a)
  VisibleCurried :: forall a -> Show a => Eq a => a -> T a

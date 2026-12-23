{-# LANGUAGE GADTs #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE TypeAbstractions #-}
module PatSynVisForAllFailDupAt where

data U a b where
  MkU :: forall a. forall b -> (a, b) -> U a b

-- Duplicate binder across @a and visible a on the LHS is rejected.
pattern Q :: forall a. forall b -> (a, b) -> U a b
pattern Q @a a p = MkU @a a p

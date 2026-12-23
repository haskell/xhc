{-# LANGUAGE GADTs #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RequiredTypeArguments #-}

module PatSynVisForAllFailInfix where

data T a where
  MkT :: forall a -> a -> T a

-- Infix pattern synonym with a visible forall is rejected.
pattern (:+) :: forall a -> a -> T a
pattern a :+ x = MkT a x

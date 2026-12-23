{-# LANGUAGE GADTs #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RequiredTypeArguments #-}

module PatSynVisForAllFailVisTyArgBoundAsTerm where

data Pair = MkPair Int Int

-- Visible type parameter on the LHS is bound as a term variable on the RHS.
pattern P :: forall a -> Int -> Pair
pattern P a x <- MkPair a x

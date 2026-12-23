{-# LANGUAGE GADTs #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RequiredTypeArguments #-}

module PatSynVisForAllFailUnboundEx where

data Box where
  MkBox :: Show a => a -> Box

-- Visible existential parameter is not bound by the RHS pattern.
pattern BadEx :: forall. () => forall a -> Show a => a -> Box
pattern BadEx a v <- MkBox v

{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE PatternSynonyms #-}
module PatSynVisForAllFailTypeTerm where

-- (type x) at a term-argument position without a visible forall is rejected.
pattern P (type x) = Just x

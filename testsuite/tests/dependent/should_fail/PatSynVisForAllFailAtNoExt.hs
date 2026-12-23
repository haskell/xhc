{-# LANGUAGE ExplicitForAll #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ScopedTypeVariables #-}
module PatSynVisForAllFailAtNoExt where

-- Invisible @a binder on a pattern synonym LHS requires TypeAbstractions.
pattern Q :: forall a. a -> Maybe a
pattern Q @a x = Just (x :: a)

{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, PatternSynonyms #-}
{-# LANGUAGE ScopedTypeVariables, TypeApplications #-}
module SystemDEMobileEnumerationFail where

import GHC.TerminationMode (L)

erased :: forall (b %L :: Bool). Bool
erased = True

accepts :: Bool %L -> Bool
accepts b = not b

bare :: Bool -> Bool
bare p = erased @p

scrutinee :: Bool -> Bool
scrutinee p = case p of
  b@True -> erased @p
  _      -> False

lazyPattern :: Bool -> Bool
lazyPattern p = case p of
  b@(~True) -> erased @b

fallback :: Bool -> Bool
fallback p = case p of
  b@True -> True
  b@_    -> erased @b

pattern T :: Bool
pattern T = True

synonym :: Bool -> Bool
synonym p = case p of
  b@T -> erased @b
  _   -> False

whole :: Bool -> Bool
whole p = (id accepts) (case p of {False -> False; True -> True})

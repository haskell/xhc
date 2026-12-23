module ImportedAliasRuleFailProv (f, g) where

{-# NOINLINE [0] g #-}
g :: Bool -> Bool
g x = x

{-# RULES "g/not" forall x. g x = not x #-}

f :: Bool -> Bool
f = g

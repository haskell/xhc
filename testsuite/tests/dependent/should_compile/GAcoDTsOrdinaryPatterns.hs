{-# LANGUAGE GAcoDTs #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeAbstractions #-}

module GAcoDTsOrdinaryPatterns where

data Ordinary a where
  OfBool :: Bool -> Ordinary Bool

pattern Wrapped :: Bool -> Ordinary Bool
pattern Wrapped b = OfBool b

unwrap :: Ordinary Bool -> Bool
unwrap (Wrapped b) = b

keep :: Ordinary Bool -> Ordinary Bool
keep (x@(OfBool _)) = x

data Box where
  Box :: forall a. a -> Box

observe :: Box -> Bool
observe (Box @a _) = True

identity :: a -> a
identity (x) = x

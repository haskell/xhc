{-# LANGUAGE DependentTypes, StrictData #-}

module UnpackRetainedWitnessProvider where

data Tag (n :: Int) = Tag

data Independent where
  Independent :: foreach (n :: Int) -> Independent

data Dependent where
  Dependent :: foreach (n :: Int) -> Tag n -> Dependent

{-# NOINLINE tag #-}
tag :: foreach (n :: Int) -> Tag n
tag _ = Tag

{-# NOINLINE readTag #-}
readTag :: foreach (n :: Int) -> Tag n -> Int
readTag n Tag = n

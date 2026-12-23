{-# LANGUAGE DependentTypes, NoStrictData #-}

module UnpackRetainedWitnessLazy where

data Lazy where
  Lazy :: foreach (n :: Int) -> Lazy

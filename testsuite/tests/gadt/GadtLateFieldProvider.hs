{-# LANGUAGE GADTs, RequiredTypeArguments, DependentTypes #-}
module GadtLateFieldProvider where

data Late where
  Late :: Int -> forall a -> !a -> Late

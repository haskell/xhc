{-# LANGUAGE GADTs, RequiredTypeArguments, DependentTypes #-}
module TerminalGadtContextScope where

data G a b where
  Scope :: forall a. Show b => a -> forall b -> G a b

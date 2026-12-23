{-# LANGUAGE GAcoDTs #-}

module NamedAmbiguous where

data First a where
  Make :: a -> First a
  first :: First a -> a

data Second a where
  Make :: a -> Second a
  second :: Second a -> a

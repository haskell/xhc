{-# LANGUAGE DependentTypes #-}
module NativeTypeVariableSomeFail where

-- some is a keyword in type syntax, so it cannot name a type variable.
idSome :: some -> some
idSome x = x

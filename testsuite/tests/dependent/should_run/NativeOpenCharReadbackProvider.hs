{-# LANGUAGE DependentTypes #-}
module NativeOpenCharReadbackProvider
  ( literalChar (..)
  , literalLeft (..)
  , literalRight (..)
  , hiddenChar
  ) where

literalChar :: Bool -> Char
literalChar _ = 'λ'

literalLeft :: Bool -> (Char, Bool)
literalLeft b = ('λ', b)

literalRight :: Bool -> (Bool, Char)
literalRight b = (b, 'λ')

hiddenChar :: Bool -> Char
hiddenChar _ = 'λ'

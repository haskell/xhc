{-# LANGUAGE Haskell2010, NoDependentTypes #-}
module NativeClosedOverloadedStringLib (Spelling(..), retainsSurrogate) where

import Data.String (IsString(..))

newtype Spelling = Spelling String

instance IsString Spelling where
  fromString = Spelling . reverse

retainsSurrogate :: Spelling -> Bool
retainsSurrogate (Spelling s) = s == "\xD800"

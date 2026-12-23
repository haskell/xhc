{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -fwrite-source-equations #-}

module HaddockPromotedTermLinksPrim
  ( myId (..)
  , (.==) (..)
  ) where

myId :: a -> a
myId x = x

(.==) :: Bool -> Bool -> Bool
True  .== True  = True
False .== False = True
_     .== _     = False

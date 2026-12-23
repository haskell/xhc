{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module NativePromotedNestedComprehensionDefault where

import GHC.List (List)

type Select (rows :: List (List Bool)) = [b | row <- rows, b <- row, b]

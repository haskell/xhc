{-# LANGUAGE LinearTypes #-}
module Provider (Plain(..)) where

import GHC.Exts (Multiplicity(Many))

data Plain a = Plain { field :: a, spare %Many :: Bool }

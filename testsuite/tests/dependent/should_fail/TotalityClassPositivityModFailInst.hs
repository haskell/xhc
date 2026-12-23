{-# LANGUAGE DependentTypes #-}
module TotalityClassPositivityModFailInst where

import TotalityClassPositivityModFailClass

instance Into (T Into Falso) where into t = t

f :: Into a => a -> Falso
f x = case into x of C h -> h x

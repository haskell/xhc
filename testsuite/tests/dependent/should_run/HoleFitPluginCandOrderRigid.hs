{-# OPTIONS_GHC -fdefer-typed-holes #-}
module HoleFitPluginCandOrderRigid where

import qualified HoleFitPluginCandOrderProv as P (polyGreLem)

rigidHole :: a -> a
rigidHole x = _

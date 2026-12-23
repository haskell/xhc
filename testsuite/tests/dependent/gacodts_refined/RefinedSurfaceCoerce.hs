{-# LANGUAGE DataKinds #-}

module RefinedSurfaceCoerce where

import Data.Coerce (coerce)
import RefinedSurfaceProvider

forged :: Prefix 'Zero Bool -> Prefix ('Succ 'Zero) Bool
forged = coerce

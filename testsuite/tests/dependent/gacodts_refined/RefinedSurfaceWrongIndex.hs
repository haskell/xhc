{-# LANGUAGE DataKinds #-}

module RefinedSurfaceWrongIndex where

import RefinedSurfaceProvider

absent :: Prefix 'Zero Bool -> Bool
absent = peek

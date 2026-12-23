{-# LANGUAGE Modifiers #-}
{-# LANGUAGE NoDependentTypes, NoLogicalTypes #-}
{-# OPTIONS_GHC -Wno-unrecognised-modifiers #-}

module SystemDEProgrammaticOff (keepExistingArrow) where

import GHC.Matchability (U)

keepExistingArrow :: Int %U -> Int
keepExistingArrow x = x

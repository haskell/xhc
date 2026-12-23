{-# LANGUAGE DependentTypes, ScopedTypeVariables #-}
module NativeScopedOrphanRule () where

import NativeScopedOrphanProvider (answer, scoped)

{-# RULES "answer/scoped" forall (x :: Bool). answer (scoped x) = False #-}

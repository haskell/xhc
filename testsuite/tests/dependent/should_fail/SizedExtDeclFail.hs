{-# LANGUAGE DependentTypes, SizedTypes, ScopedTypeVariables, TypeApplications, GADTs #-}
module SizedExtDeclFail where

import GHC.Size

-- 1. Agda #1946 at ExtSize: contravariant ExtSize on an inductive datatype (GHC-92851).
data BadContraExt (s :: ExtSize)
  = MkBadContraExt (Delayed s (\j -> BadContraExt (Fin j)))

-- 2. Non-decreasing ExtSize recursion (GHC-92852).
data BadLoopExt (s :: ExtSize)
  = MkBadLoopExt (BadLoopExt s)

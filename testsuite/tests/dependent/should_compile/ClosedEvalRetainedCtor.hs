{-# LANGUAGE DependentTypes, NoListTuplePuns #-}

-- Check that closed compile-time evaluation decodes promoted constructors that
-- carry a promotable retained witness.
module ClosedEvalRetainedCtor where

import Data.Type.Equality ((:~:) (Refl))
import ClosedEvalRetainedCtorDefs

okE :: acceptsE (ELam (EVar FZ)) :~: True
okE = Refl

okD :: acceptsD (MkDecl Z (ELam (EVar FZ))) :~: True
okD = Refl

{-# LANGUAGE DataKinds, DependentTypes, UndecidableInstances #-}
-- Check that methods whose body is GHC.TypeError.unsatisfiable under an
-- Unsatisfiable class context verify as total.
module TotalityUnsatisfiable where

import GHC.TypeError (ErrorMessage (..), Unsatisfiable, unsatisfiable)

class C a where
  cVal :: a -> Int
  cPair :: a -> a -> Int

data NoInst = NoInst

instance Unsatisfiable (Text "No C instance for NoInst") => C NoInst where
  cVal _ = unsatisfiable
  cPair _ _ = unsatisfiable

{-# TOTAL useUnsat #-}
useUnsat :: Unsatisfiable (Text "impossible") => Int -> Int
useUnsat _ = unsatisfiable

-- Provider module compiled without -fwrite-totality so its instance stays
-- unchecked in importing modules.
module TotalityInstancesFailUnchecked
  ( T (..)
  , C (..)
  ) where

data T = T

class C a where
  uncheckedOp :: a -> a

instance C T where
  uncheckedOp x = x

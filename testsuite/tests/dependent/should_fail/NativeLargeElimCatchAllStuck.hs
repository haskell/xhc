{-# LANGUAGE DependentTypes #-}

-- A catch-all row does not apply to a rigid argument: an earlier row can
-- still match it.
module NativeLargeElimCatchAllStuck where

import Data.Kind (Type)

data T = MkT | Other

g :: T -> Type
g MkT = Int
g _   = Bool

stuck :: foreach (t :: T) -> g t
stuck _ = True

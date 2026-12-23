{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, NoListTuplePuns #-}

-- The expansion of a catch-all row can make exponentially many rows: each
-- earlier row looks at two other fields, so each earlier row splits each
-- expanded row in three. Above a limit, the table declines, so the call
-- stays stuck.
module IndexedLargeElimExpandLimit where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data W = MkW Bool Bool Bool Bool Bool Bool Bool Bool Bool Bool Bool Bool

f :: W -> Type
f (MkW True True _ _ _ _ _ _ _ _ _ _) = Int
f (MkW _ _ True True _ _ _ _ _ _ _ _) = Int
f (MkW _ _ _ _ True True _ _ _ _ _ _) = Int
f (MkW _ _ _ _ _ _ True True _ _ _ _) = Int
f (MkW _ _ _ _ _ _ _ _ True True _ _) = Int
f (MkW _ _ _ _ _ _ _ _ _ _ True True) = Int
f _ = Bool

pM :: f (MkW False False False False False False False False False False False False) :~: Bool
pM = Refl

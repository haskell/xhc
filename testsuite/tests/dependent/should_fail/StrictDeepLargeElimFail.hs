{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, NoListTuplePuns #-}

-- The term match of the first row evaluates the field of MkD2 to compare
-- it with NoSB. For the call MkD2 (MkSB b) this forces b, because the
-- field of MkSB is strict. Thus the call must stay stuck for a rigid b,
-- although MkSB is below the first position where the second row has a
-- variable.
module StrictDeepLargeElimFail where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data SB = MkSB !Bool | NoSB

data D2 = MkD2 SB

k :: D2 -> Type
k (MkD2 NoSB) = Int
k _ = Bool

rK :: forall (b :: Bool). k (MkD2 (MkSB b)) :~: Bool
rK = Refl

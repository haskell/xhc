{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, TypeFamilies, NoListTuplePuns #-}

-- The calls stay stuck.
module DataFamLargeElimLocalFail where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data family DF a

data instance DF Bool = DT | DU Bool

-- An instance with no constructors. GHC checks it after the calls, so the
-- calls do not reduce in this module.
data instance DF Int

g :: DF Bool -> Type
g DT = Int
g (DU _) = Bool

rE :: g DT :~: Int
rE = Refl

-- The argument is rigid.
rX :: forall (x :: DF Bool). g x :~: Int
rX = Refl

-- A deriving clause keeps this instance in the later batch.
data family DS a
data instance DS Bool = SA deriving Show

s :: DS Bool -> Type
s SA = Int

rS :: s SA :~: Int
rS = Refl

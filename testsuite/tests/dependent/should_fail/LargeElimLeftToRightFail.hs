{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, NoListTuplePuns #-}

-- A large elimination must not reduce a call that the term call cannot
-- reduce. Each call below has a rigid variable at a position that an
-- earlier row looks at first, so the term call is stuck there.
module LargeElimLeftToRightFail where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data P = MkP Bool Bool

kp :: P -> Type
kp (MkP True True) = Int
kp (MkP _ False) = Bool
kp (MkP False True) = Char

rKp :: forall (x :: Bool). kp (MkP x False) :~: Bool
rKp = Refl

kq :: P -> Type
kq (MkP True True) = Int
kq _ = Bool

rKq :: forall (x :: Bool). kq (MkP x False) :~: Bool
rKq = Refl

k2 :: P -> Type
k2 (MkP True True) = Int
k2 (MkP _ _) = Bool

rK2 :: forall (x :: Bool). k2 (MkP x False) :~: Bool
rK2 = Refl

-- Two rows with the same right-hand side: the term call cg x still looks
-- at x first.
cg :: Bool -> Type
cg True = Int
cg _ = Int

rCg :: forall (x :: Bool). cg x :~: Int
rCg = Refl

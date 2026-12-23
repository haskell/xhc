{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, NoListTuplePuns #-}

-- A large elimination matches its rows from left to right, as the term
-- does. These calls reduce, because the term call does not look at the
-- rigid variable. See LargeElimLeftToRightFail for the calls that must stay
-- stuck.
module LargeElimLeftToRight where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data P = MkP Bool Bool

kp :: P -> Type
kp (MkP True True) = Int
kp (MkP _ False) = Bool
kp (MkP False True) = Char

pKp0 :: kp (MkP True False) :~: Bool
pKp0 = Refl

pKp1 :: kp (MkP False False) :~: Bool
pKp1 = Refl

pKp2 :: kp (MkP False True) :~: Char
pKp2 = Refl

pKp3 :: kp (MkP True True) :~: Int
pKp3 = Refl

kq :: P -> Type
kq (MkP True True) = Int
kq _ = Bool

pKq0 :: kq (MkP False False) :~: Bool
pKq0 = Refl

pKq1 :: kq (MkP True False) :~: Bool
pKq1 = Refl

-- The first row fails at the first field, so y is not looked at.
pKq2 :: forall (y :: Bool). kq (MkP False y) :~: Bool
pKq2 = Refl

cg :: Bool -> Type
cg True = Int
cg _ = Int

pCg0 :: cg False :~: Int
pCg0 = Refl

pCg1 :: cg True :~: Int
pCg1 = Refl

-- A large enumeration with one constructor row and a catch-all. The rows
-- have different right-hand sides, so the catch-all is not expanded.
data E = E0 | E1 | E2 | E3 | E4 | E5 | E6 | E7

ge :: E -> Type
ge E0 = Int
ge _ = Bool

pGe :: ge E5 :~: Bool
pGe = Refl

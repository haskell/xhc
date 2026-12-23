{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, NoListTuplePuns #-}

module StrictFieldTermTableFail where

import Data.Type.Equality ((:~:) (Refl))
import StrictFieldTermTableLib

-- The term call forces each strict field.
rK :: forall (b :: Bool) (m :: Nat). fk2 (KRZ b) m :~: m
rK = Refl

rB :: forall (b :: Bool) (m :: Nat). fb (MkSB b) m :~: m
rB = Refl

rNested :: forall (b :: Bool) (m :: Nat). choose (MkBox (Both False b)) m :~: m
rNested = Refl

-- The table cannot enumerate these field types.
data SA a = MkSA !a
data SI = MkSI !Int

fa :: forall a. SA a -> Nat -> Nat
fa (MkSA _) m = m

fi :: SI -> Nat -> Nat
fi (MkSI _) m = m

rA :: forall (x :: Bool) (m :: Nat). fa (MkSA x) m :~: m
rA = Refl

rI :: forall (i :: Int) (m :: Nat). fi (MkSI i) m :~: m
rI = Refl

-- A strict field type that reaches itself makes the table decline.
data Rec = Base | Step !Rec

rec :: Rec -> Nat -> Nat
rec Base m = m
rec (Step _) m = S m

rRec :: forall (m :: Nat). rec (Step Base) m :~: S m
rRec = Refl

-- Nine Boolean fields would make 512 rows.
data Wide = MkWide !Bool !Bool !Bool !Bool !Bool !Bool !Bool !Bool !Bool

wide :: Wide -> Nat -> Nat
wide (MkWide _ _ _ _ _ _ _ _ _) m = m

rWide :: forall (m :: Nat).
         wide (MkWide True True True True True True True True True) m :~: m
rWide = Refl

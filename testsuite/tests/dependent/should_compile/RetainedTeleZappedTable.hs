{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, NoListTuplePuns #-}

module RetainedTeleZappedTable where

import Data.Type.Equality ((:~:) (Refl))
import RetainedTeleZappedTableLib

shiftVarCase :: forall (s :: Sort) (c :: Nat) (x :: Nat).
                shiftTm c (Var s x) :~: Var s (shiftVar c x)
shiftVarCase = Refl

shiftConAll :: forall (c :: Nat) (b :: Tm STy).
               shiftTm c (Con OAll (ACons (Under (Here b)) ANil))
               :~: Con OAll (ACons (Under (Here (shiftTm (S c) b))) ANil)
shiftConAll = Refl

shiftConArr :: forall (c :: Nat) (a :: Tm STy) (b :: Tm STy).
               shiftTm c (Con OArr (ACons (Here a) (ACons (Here b) ANil)))
               :~: Con OArr (ACons (Here (shiftTm c a)) (ACons (Here (shiftTm c b)) ANil))
shiftConArr = Refl

shiftConApp :: forall (c :: Nat) (f :: Tm SE) (x :: Tm SE).
               shiftTm c (Con OApp (ACons (Here f) (ACons (Here x) ANil)))
               :~: Con OApp (ACons (Here (shiftTm c f)) (ACons (Here (shiftTm c x)) ANil))
shiftConApp = Refl

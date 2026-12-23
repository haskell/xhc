{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, NoListTuplePuns #-}

-- Check equations and inductive proofs over computed-result retained
-- constructors (Con :: foreach (o :: Op) -> Args (arity o) -> Tm (sortOf o)).
module RetainedSortedResultDesc where

import Data.Type.Equality ((:~:) (Refl))
import GHC.List (List)
import RetainedSortedResultDescLib

plus :: Nat -> Nat -> Nat
plus Z     n = n
plus (S m) n = S (plus m n)

shiftVarCase :: forall (s :: Sort) (c :: Nat) (x :: Nat).
                shiftTm c (Var s x) :~: Var s (shiftVar c x)
shiftVarCase = Refl

shiftConPoly :: forall (o :: Op) (c :: Nat) (as :: Args (arity o)).
                shiftTm c (Con o as) :~: Con o (shiftArgs c as)
shiftConPoly = Refl

shiftConCase :: forall (c :: Nat) (b :: Tm STy).
                shiftTm c (Con OAll (ACons (Under (Here b)) ANil))
                :~: Con OAll (ACons (Under (Here (shiftTm (S c) b))) ANil)
shiftConCase = Refl

shiftReplCase :: forall (c :: Nat) (a :: Tm STy) (e :: Tm SE).
                 shiftRepl c ('Repl a e) :~: 'Repl (shiftTm c a) (shiftTm c e)
shiftReplCase = Refl

substNil :: forall (c :: Nat) (r :: Repl). substArgs c r ANil :~: ANil
substNil = Refl

substUnder :: forall (c :: Nat) (r :: Repl) (b :: Tm STy).
              substArg c r (Under (Here b))
              :~: Under (Here (substTm (S c) (shiftRepl Z r) b))
substUnder = Refl

substConPoly :: forall (o :: Op) (c :: Nat) (r :: Repl) (as :: Args (arity o)).
                substTm c r (Con o as) :~: Con o (substArgs c r as)
substConPoly = Refl

substConCase :: forall (c :: Nat) (r :: Repl) (b :: Tm STy).
                substTm c r (Con OAll (ACons (Under (Here b)) ANil))
                :~: Con OAll (ACons (Under (Here (substTm (S c) (shiftRepl Z r) b))) ANil)
substConCase = Refl

substConLam :: forall (c :: Nat) (r :: Repl) (a :: Tm STy) (b :: Tm SE).
               substTm c r (Con OLam (ACons (Here a) (ACons (Under (Here b)) ANil)))
               :~: Con OLam (ACons (Here (substTm c r a))
                                   (ACons (Under (Here (substTm (S c) (shiftRepl Z r) b))) ANil))
substConLam = Refl

pickTy :: forall (a :: Tm STy) (e :: Tm SE). pick STy ('Repl a e) :~: a
pickTy = Refl

congCon :: forall (o :: Op) (as1 :: Args (arity o)) (as2 :: Args (arity o)).
           as1 :~: as2 -> Con o as1 :~: Con o as2
congCon Refl = Refl

congVar :: forall (s :: Sort) (x1 :: Nat) (x2 :: Nat).
           x1 :~: x2 -> Var s x1 :~: Var s x2
congVar Refl = Refl

congACons :: forall (f :: Field) (fs :: List Field)
                    (a1 :: Arg f) (a2 :: Arg f) (as1 :: Args fs) (as2 :: Args fs).
             a1 :~: a2 -> as1 :~: as2 -> ACons a1 as1 :~: ACons a2 as2
congACons Refl Refl = Refl

congHere :: forall (s :: Sort) (t1 :: Tm s) (t2 :: Tm s).
            t1 :~: t2 -> Here t1 :~: Here t2
congHere Refl = Refl

congUnder :: forall (f :: Field) (a1 :: Arg f) (a2 :: Arg f).
             a1 :~: a2 -> Under a1 :~: Under a2
congUnder Refl = Refl

congS :: forall (x :: Nat) (y :: Nat). x :~: y -> S x :~: S y
congS Refl = Refl

shiftShiftVar :: foreach (d :: Nat) (c :: Nat) (x :: Nat) ->
                 shiftVar (plus d (S c)) (shiftVar d x) :~: shiftVar d (shiftVar (plus d c) x)
shiftShiftVar Z Z _         = Refl
shiftShiftVar Z (S _) Z     = Refl
shiftShiftVar Z (S _) (S _) = Refl
shiftShiftVar (S _) _ Z     = Refl
shiftShiftVar (S d) c (S x) = congS (shiftShiftVar d c x)

shiftShiftTm :: forall {s :: Sort}. foreach (d :: Nat) (c :: Nat) (t :: Tm s) ->
                shiftTm (plus d (S c)) (shiftTm d t) :~: shiftTm d (shiftTm (plus d c) t)
shiftShiftTm d c (Var s x)  = congVar @s (shiftShiftVar d c x)
shiftShiftTm d c (Con o as) = congCon @o (shiftShiftArgs d c as)

shiftShiftArgs :: forall {fs :: List Field}. foreach (d :: Nat) (c :: Nat) (as :: Args fs) ->
                  shiftArgs (plus d (S c)) (shiftArgs d as) :~: shiftArgs d (shiftArgs (plus d c) as)
shiftShiftArgs _ _ ANil         = Refl
shiftShiftArgs d c (ACons a as) = congACons (shiftShiftArg d c a) (shiftShiftArgs d c as)

shiftShiftArg :: forall {f :: Field}. foreach (d :: Nat) (c :: Nat) (a :: Arg f) ->
                 shiftArg (plus d (S c)) (shiftArg d a) :~: shiftArg d (shiftArg (plus d c) a)
shiftShiftArg d c (Here t)  = congHere (shiftShiftTm d c t)
shiftShiftArg d c (Under a) = congUnder (shiftShiftArg (S d) c a)

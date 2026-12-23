{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, NoListTuplePuns #-}

-- Check same-module early closure tables over a computed-result retained
-- constructor (Con :: foreach (o :: Op) -> Args (arity o) -> Tm (sortOf o)).
module RetainedSortedResultDescEarly where

import Data.Type.Equality ((:~:) (Refl))
import GHC.List (List)

data Nat = Z | S Nat

data Sort = STy | SE

data Field = FOne Sort | FUnder Field

data Op = OAll | OLam

sortOf :: Op -> Sort
sortOf OAll = STy
sortOf OLam = SE

arity :: Op -> List Field
arity OAll = [FUnder (FOne STy)]
arity OLam = [FOne STy, FUnder (FOne SE)]

data Tm (s :: Sort) where
  Var :: foreach (s :: Sort) -> Nat -> Tm s
  Con :: foreach (o :: Op) -> Args (arity o) -> Tm (sortOf o)

data Args (fs :: List Field) where
  ANil  :: Args []
  ACons :: Arg f -> Args fs -> Args (f : fs)

data Arg (f :: Field) where
  Here  :: Tm s -> Arg (FOne s)
  Under :: Arg f -> Arg (FUnder f)

shiftVar :: Nat -> Nat -> Nat
shiftVar Z x         = S x
shiftVar (S _) Z     = Z
shiftVar (S c) (S x) = S (shiftVar c x)

shiftTm :: forall {s :: Sort}. Nat -> Tm s -> Tm s
shiftTm c (Var s x)  = Var s (shiftVar c x)
shiftTm c (Con o as) = Con o (shiftArgs c as)

shiftArgs :: forall {fs :: List Field}. Nat -> Args fs -> Args fs
shiftArgs _ ANil         = ANil
shiftArgs c (ACons a as) = ACons (shiftArg c a) (shiftArgs c as)

shiftArg :: forall {f :: Field}. Nat -> Arg f -> Arg f
shiftArg c (Here t)  = Here (shiftTm c t)
shiftArg c (Under a) = Under (shiftArg (S c) a)

earlyShiftPoly :: forall (o :: Op) (c :: Nat) (as :: Args (arity o)).
                  shiftTm c (Con o as) :~: Con o (shiftArgs c as)
earlyShiftPoly = Refl

earlyShiftOAll :: forall (c :: Nat) (b :: Tm STy).
                  shiftTm c (Con OAll (ACons (Under (Here b)) ANil))
                  :~: Con OAll (ACons (Under (Here (shiftTm (S c) b))) ANil)
earlyShiftOAll = Refl

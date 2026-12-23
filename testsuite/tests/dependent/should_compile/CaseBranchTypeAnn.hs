{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, NoListTuplePuns #-}
-- A type annotation inside a dependent case branch sees the refinement of the
-- scrutinee, also when the result type of the case does not mention it.
module CaseBranchTypeAnn where

import Data.Type.Equality ((:~:) (Refl))
import RetainedFieldTableLib

data Proxy (a :: k) = Proxy

isZ :: Nat -> Bool
isZ Z     = True
isZ (S _) = False

-- Expression signature on a structural scrutinee.
annotated :: foreach (t :: Nat) -> Bool
annotated t = case t of
  Z   -> case (Refl :: isZ t :~: True) of Refl -> True
  S _ -> True

-- Expression signature mentioning the matched field.
annotatedS :: foreach (t :: Nat) -> Bool
annotatedS t = case t of
  Z   -> True
  S k -> case (Refl :: t :~: S k) of Refl -> True

-- Visible type application and local let signature in a branch.
annotatedVtaAndLet :: foreach (t :: Nat) -> Bool
annotatedVtaAndLet t = case t of
  Z ->
    let pf :: isZ t :~: True
        pf = Refl
    in case id @(isZ t :~: True) pf of Refl -> True
  S _ -> True

-- Wildcard fallback on a structural scrutinee.
data Color = Red | Green | Blue

isRed :: Color -> Bool
isRed Red = True
isRed _   = False

annotatedFallback :: foreach (c :: Color) -> Bool
annotatedFallback c = case c of
  Red -> case (Refl :: isRed c :~: True) of Refl -> True
  _   -> True

-- Nested dependent cases with a branch signature mentioning both scrutinees.
annotatedNested :: foreach (a :: Nat) (b :: Nat) -> Bool
annotatedNested a b = case a of
  Z -> case b of
    Z   -> case (Refl :: plus a b :~: Z) of Refl -> True
    S _ -> True
  S _ -> True

-- Expression signature on an opaque datatype with a retained constructor.
annotatedTm :: forall (n :: Nat). foreach (t :: Tm n) -> Bool
annotatedTm t = case t of
  Var _    -> case (Refl :: isVar t :~: True) of Refl -> True
  Con _ as -> case (Refl :: sizeTm t :~: S (sizeArgs as)) of Refl -> True

-- Expression signature on an indexed GADT scrutinee.
annotatedArgs :: forall (m :: Nat) (n :: Nat). foreach (as :: Args m n) -> Bool
annotatedArgs as = case as of
  ANil         -> case (Refl :: sizeArgs as :~: Z) of Refl -> True
  ACons t rest -> case (Refl :: sizeArgs as :~: plus (sizeTm t) (sizeArgs rest)) of Refl -> True

-- A non-dependent case whose branch mentions the scrutinee harmlessly in a
-- type annotation still compiles when it has guards or a shadowing forall.
nonDepShadowed :: Bool -> foreach (t :: Nat) -> Bool
nonDepShadowed flag t = case t of
  _ | flag ->
    let f :: forall (t :: Nat). Proxy t -> Bool
        f _ = True
    in case (Proxy :: Proxy t) of Proxy -> f @Z Proxy
  _ -> False

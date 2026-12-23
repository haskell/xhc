{-# LANGUAGE DependentTypes, TypeFamilies, UndecidableInstances #-}
-- The variable 'a' occurs only under type families, so the ambiguity check
-- rejects 'step'. With -dcore-lint, the rewriter checks each zapped
-- coercion. The reduct of 'Nt' gets a cast whose kind mentions an earlier
-- zapped coercion. That check must zonk the rewritten type.
-- See (ZapCheck1) in Note [Core Lint and zapped coercions] in
-- GHC.Tc.Solver.Rewrite.
module ZapCheckCastKind where

import Data.Kind (Type)

type family FObj (f :: Type) (a :: objC) :: objD

type family FMap (f :: Type) (homC :: objC -> objC -> Type) (homD :: objD -> objD -> Type)
                 (a :: objC) (b :: objC) (m :: homC a b) :: homD (FObj f a) (FObj f b)

type family Nt (homD :: objD -> objD -> Type) (f :: Type) (g :: Type) (a :: objC)
               :: homD (FObj f a) (FObj g a)

type family CompMor (hom :: obj -> obj -> Type) (a :: obj) (b :: obj) (c :: obj)
                    (g :: hom b c) (f :: hom a b) :: hom a c

type family Base (hom :: obj -> obj -> Type) (x :: obj) (y :: obj) :: hom x y

data CompF (g :: Type) (f :: Type) (homD :: objD -> objD -> Type)
type instance FObj (CompF g f (homD :: objD -> objD -> Type)) (a :: objC) = FObj @objD g (FObj @objC @objD f a)

type instance Nt homD f1 f2 a = Base homD (FObj f1 a) (FObj f2 a)

newtype EqMor (hom :: obj -> obj -> Type) (a :: obj) (b :: obj) (f :: hom a b) (g :: hom a b) = MkEqMor ()

data Pin (homC :: objC -> objC -> Type) (homD :: objD -> objD -> Type) (f :: Type) (g :: Type) = MkPin

step :: forall {objC} {objD} {homC :: objC -> objC -> Type} {homD :: objD -> objD -> Type}
               {f1 :: Type} {f2 :: Type} {g :: Type} (a :: objC).
    Pin homC homD f1 g -> Pin homC homD f2 g ->
    EqMor homD (FObj @objC @objD f1 a) (FObj (CompF f1 (CompF g f1 homD) homC) a)
      (Base homD (FObj @objC @objD f1 a) (FObj (CompF f1 (CompF g f1 homD) homC) a))
      (CompMor homD (FObj @objC @objD f1 a) (FObj (CompF f1 (CompF g f2 homD) homC) a)
         (FObj (CompF f1 (CompF g f1 homD) homC) a)
         (FMap f1 homC homD (FObj (CompF g f2 homD) a) (FObj (CompF g f1 homD) a)
            (FMap g homD homC (FObj @objC @objD f2 a) (FObj @objC @objD f1 a) (Nt homD f2 f1 a)))
         (Base homD (FObj @objC @objD f1 a) (FObj (CompF f1 (CompF g f2 homD) homC) a)))
step _ _ = MkEqMor ()

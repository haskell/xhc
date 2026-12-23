{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, PolyKinds, RankNTypes,
             StandaloneKindSignatures, TypeFamilies, UndecidableInstances #-}
-- Regression test: inserting two inert type-family equalities whose shared
-- argument differs only in CastTy casts (with unzonked metavariables in the
-- cast kinds) must not overwrite the first constraint when LooseTypeMap
-- expands from SingletonMap to MultiMap.
module LooseTypeMapCastKey where

import Data.Kind (Type)

data IdF
data CompF

type family F (tag :: Type) (x :: obj) :: obj
type instance F IdF x = x
type instance F CompF x = Wrap x

type family Wrap (x :: obj) :: obj

type family Combine (h :: obj -> obj -> Type) (x :: obj) (y :: obj) (z :: obj)
                    (f :: h y z) (g :: h x y) :: h x z

type family Nt (tag :: Type) (h :: obj -> obj -> Type) (x :: obj) :: h (F CompF x) (F IdF x)
type family MapM (h :: obj -> obj -> Type) (a :: obj) (b :: obj) (m :: h a b)
                 :: h (F CompF a) (F CompF b)

data EqP (h :: obj -> obj -> Type) (x :: obj) (y :: obj) (p :: h x y) (q :: h x y) = MkEqP

data Nat (h :: obj -> obj -> Type)
  = MkNat
      (forall {a :: obj} {b :: obj}.
         foreach (m :: h a b) ->
         EqP h (F CompF a) (F IdF b)
             (Combine h (F CompF a) (F IdF a) (F IdF b) m (Nt Int h a))
             (Combine h (F CompF a) (F CompF b) (F IdF b) (Nt Int h b) (MapM h a b m)))

useBoth
  :: forall {obj} {h :: obj -> obj -> Type} {x :: obj} {z :: obj}.
     foreach (lhs :: h x z) (rhs :: h x z) ->
     EqP h x z lhs rhs -> ()
useBoth _ _ _ = ()

repro
  :: forall {obj} {h :: obj -> obj -> Type} {c :: obj}.
     Nat h ->
     foreach (ep :: h (F CompF c) (F IdF c))
             (g1 :: h (F CompF (F CompF c)) (F CompF c))
             (g2 :: h (F CompF (F CompF c)) (F CompF c))
             (lhs :: h (Wrap (Wrap c)) c)
             (rhs :: h (Wrap (Wrap c)) c) ->
     ( ep ~ Nt Int h c
     , g1 ~ Nt Int h (Wrap c)
     , g2 ~ MapM h (Wrap c) c ep
     , Combine h (Wrap (Wrap c)) (Wrap c) c ep g1 ~ lhs
     , Combine h (Wrap (Wrap c)) (Wrap c) c ep g2 ~ rhs
     )
  => ()
repro (MkNat nat) ep _ _ lhs rhs = useBoth lhs rhs (nat ep)

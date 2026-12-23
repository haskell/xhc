{-# LANGUAGE DataKinds, DependentTypes, GADTs, PolyKinds, TypeFamilies, TypeOperators #-}
-- Negative controls for sealed equational-law existentials and open families
-- in strict positivity: any exposure through eq_spec, universal parameters,
-- concrete type constructors, transitive existential chains, value-holding
-- containers, negative recursive container instantiations, or open type
-- families must stay non-positive.
module TotalitySealedLawPosFail where

import Data.Kind (Type)
import Data.Type.Equality ((:~:))
import Data.Void (Void)

-- Positive helper used to verify that negative container instantiation stays
-- rejected.
data Assoc a where
  MkAssoc :: forall a (op :: a -> a -> a).
             (foreach (x :: a) -> op (op x x) x :~: x) -> Assoc a

data Box a = MkBox a

-- 1. Polymorphic higher-kinded existential self-application via eq_spec
-- (encodes a non-recursive inhabitant of Void if accepted).
data BadEqPoly (k :: Type) (u :: k) (a :: k) (b :: k) where
  MkBadEqPoly :: forall (k :: Type) (u :: k) (c :: k -> k) (b :: k).
                 (b :~: c (c u)) -> BadEqPoly k u (c u) b

-- 2. Higher-kinded existential self-application exposed via universal
-- parameters without eq_spec.
data BadEqNoEqSpec (a :: Type) (b :: Type) where
  MkBadEqNoEqSpec :: forall (c :: Type -> Type) (a :: Type) (b :: Type).
                     (a :~: c ()) -> (b :~: c (c ())) -> BadEqNoEqSpec a b

-- 3. Single equality field exposing both c () and c (c ()) to universals.
data BadEqSingleField (a :: Type) (b :: Type) where
  MkBadEqSingleField :: forall (c :: Type -> Type) (a :: Type) (b :: Type).
                        ('(a, b) :~: '(c (), c (c ()))) -> BadEqSingleField a b

-- 4. Binary-operator self-application exposed through eq_spec.
data BadAssoc (a :: Type) (b :: Type) where
  MkBadAssoc :: forall (op :: Type -> Type -> Type) (b :: Type).
                (b :~: op (op () ()) ()) -> BadAssoc (op () ()) b

-- 5. Binary-operator self-application exposed through universal fields.
data BadAssocNoEqSpec (a :: Type) (b :: Type) where
  MkBadAssocNoEqSpec :: forall (op :: Type -> Type -> Type) (a :: Type) (b :: Type).
                        (a :~: op () ()) -> (b :~: op (op () ()) ()) -> BadAssocNoEqSpec a b

-- 6. Transitive chain leaking an existential equality to universal parameters.
data BadChain (a :: Type) (b :: Type) where
  MkBadChain :: forall (c :: Type -> Type) (x :: Type) (a :: Type) (b :: Type).
                (x :~: c (c ())) -> (b :~: x) -> (a :~: c ()) -> BadChain a b

-- 7. Retained field binder exposed to a universal parameter alongside a law.
data BadRetained a (u :: a) where
  MkBadRetained :: forall a (u :: a) (op :: a -> a -> a).
                   foreach (e :: a) -> (op (op e e) e :~: e) -> (e :~: u) -> BadRetained a u

-- 8. Erased existential used both in a law and to the left of an arrow.
data BadExArrow where
  MkBadExArrow :: forall (op :: Type -> Type -> Type) (e :: Type).
                  (op (op e e) e :~: e) -> (e -> Void) -> BadExArrow

-- 9. Value-holding container applied to an existential higher-kinded op.
data BadBox where
  MkBadBox :: forall (op :: Type -> Type -> Type).
              (foreach (x :: Type) -> Box (op (op x x) x)) -> BadBox

-- 10. Negative recursion through Assoc's carrier parameter.
data WrapAssoc = MkWrapAssoc (Assoc WrapAssoc)

-- 11. Open type family in a field and behind a container at an existential
-- must remain non-positive.
type family MorEq (a :: Type) (f :: a) (g :: a) :: Type

newtype EqMor a (f :: a) (g :: a) = MkEqMor (MorEq a f g)

data InitialMor a where
  MkInitialMor :: forall a (u :: a). (foreach (v :: a) -> EqMor a v u) -> InitialMor a

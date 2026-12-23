{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE EmptyCase #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE ImpredicativeTypes #-}
{-# LANGUAGE LogicalTypes #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
module SystemDELogicalSoundnessBypassesFail where

import Data.Coerce (Coercible)
import Data.Kind (Type)
import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:)(Refl), type (~~))
import GHC.TerminationMode (reflectEq)

data Void

-- 1. Non-positive non-regular GADT via contravariant wrapper Op.
data Op a = Op (a -> Void)

data Bad (b :: Bool) a where
  MkOp  :: Op a -> Bad 'True a
  MkRec :: Bad 'True (Bad 'False ()) -> Bad 'False ()

reflBad :: Bad 'False () -> Bad 'False ()
reflBad x = reflectEq (Refl :: Bad 'False () :~: Bad 'False ()) x

-- 2. Non-positive recursion hidden in GADT constraint (dataConOtherTheta).
data BadTheta a where
  MkBT :: (a ~ (BadTheta a -> Void)) => a -> BadTheta a

reflBadTheta :: BadTheta Int -> BadTheta Int
reflBadTheta x = reflectEq (Refl :: BadTheta Int :~: BadTheta Int) x

-- 3. Impredicative L1 type hidden in GADT constraint on universal param.
data ImpredTheta a where
  MkImp :: (a ~ (forall b. b -> b)) => a -> ImpredTheta a

reflImpredTheta :: ImpredTheta Int -> ImpredTheta Int
reflImpredTheta x = reflectEq (Refl :: ImpredTheta Int :~: ImpredTheta Int) x

-- 4. Open type family in datatype field and direct reflectEq endpoint.
type family OpenF (a :: Type) :: Type

data BadOpenFam = MkBadOpenFam (OpenF BadOpenFam)

reflBadOpenFam :: BadOpenFam -> BadOpenFam
reflBadOpenFam x = reflectEq (Refl :: BadOpenFam :~: BadOpenFam) x

reflOpenF :: OpenF Int -> OpenF Int
reflOpenF x = reflectEq (Refl :: OpenF Int :~: OpenF Int) x

-- 5. Oversaturated / higher-order contravariant wrapper application.
data Wrap f a = MkWrap (f a)

data BadOver = MkBadOver (Wrap Op BadOver)

reflBadOver :: BadOver -> BadOver
reflBadOver x = reflectEq (Refl :: BadOver :~: BadOver) x

-- 6. Non-positive recursion hidden in GADT equality spec and Coercible constraint.
data BadEqSpec a where
  MkBadEqSpec :: BadEqSpec (BadEqSpec a -> Void)

reflBadEqSpec :: BadEqSpec Int -> BadEqSpec Int
reflBadEqSpec x = reflectEq (Refl :: BadEqSpec Int :~: BadEqSpec Int) x

data BadCoercible a where
  MkBadCoercible :: Coercible a (BadCoercible a -> Void) => a -> BadCoercible a

reflBadCoercible :: BadCoercible Int -> BadCoercible Int
reflBadCoercible x = reflectEq (Refl :: BadCoercible Int :~: BadCoercible Int) x

-- 7. Large sort (Type) in GADT equality spec (dataConEqSpecPreds) and (~~).
data ImpredEqSpec a where
  MkImpredEqSpec :: ImpredEqSpec Type

reflImpredEqSpec :: ImpredEqSpec Int -> ImpredEqSpec Int
reflImpredEqSpec x = reflectEq (Refl :: ImpredEqSpec Int :~: ImpredEqSpec Int) x

data ImpredHet a where
  MkImpredHet :: (a ~~ (forall b. b -> b)) => a -> ImpredHet a

reflImpredHet :: ImpredHet Int -> ImpredHet Int
reflImpredHet x = reflectEq (Refl :: ImpredHet Int :~: ImpredHet Int) x

-- 8. Open type family hidden in a universal TyCon parameter kind.
data BadKind (a :: OpenF Int) = MkBadKind

reflBadKind :: forall x. BadKind x -> BadKind x
reflBadKind x = reflectEq (Refl :: BadKind x :~: BadKind x) x

-- 9. Mutual non-positivity routed through a typeclass constraint.
class EvilClass where
  evilMethod :: EvilData -> Void

data EvilData where
  MkEvilData :: EvilClass => EvilData

reflEvilData :: EvilData -> EvilData
reflEvilData x = reflectEq (Refl :: EvilData :~: EvilData) x

-- 10. Stuck closed type family with a large (Type) branch.
type family SneakyClosed (b :: Bool) :: Type where
  SneakyClosed 'True  = Type
  SneakyClosed 'False = Int

reflSneakyClosed :: forall b. Proxy b -> SneakyClosed b -> SneakyClosed b
reflSneakyClosed _ x = reflectEq (Refl :: SneakyClosed b :~: SneakyClosed b) x

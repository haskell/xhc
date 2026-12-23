{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies #-}

module TotalityOccursFail where

import Data.Kind (Type)
import Data.Type.Equality ((:~:), (:~~:))
import GHC.Matchability (M, U, Matchability)

type IdU (x :: Type) = x

type family Select (tag :: Bool) :: Type %U -> Type where
  Select True = IdU

data Holder (b :: Bool)

type family Domain (a :: Type) :: Type where
  Domain (Holder True) = Bool

-- An application can erase its argument.
{-# TOTAL unmatchable #-}
unmatchable :: forall (f :: Type %U -> Type) a. f a :~: a -> Bool
unmatchable p = case p of {}

{-# TOTAL unknownMatchability #-}
unknownMatchability :: forall (m :: Matchability) (f :: Type %m -> Type) a.
  f a :~: a -> Bool
unknownMatchability p = case p of {}

-- Select does not consume its extra argument until the family reduces.
{-# TOTAL familyResult #-}
familyResult :: forall (tag :: Bool) a. Select tag a :~: a -> Bool
familyResult p = case p of {}

-- Both operands mention a only in their kinds.
{-# TOTAL kindOnly #-}
kindOnly :: forall (a :: Type) (f :: a %U -> Type) (x :: a). f x :~: a -> Bool
kindOnly p = case p of {}

-- The arrow is matchable, but Domain can erase a.
{-# TOTAL matchableKindFamily #-}
matchableKindFamily :: forall a (f :: Domain a %M -> Type) (x :: Domain a).
  f x :~: a -> Bool
matchableKindFamily p = case p of {}

-- The callback can return True when b is True.
{-# TOTAL callback #-}
callback :: forall (b :: Bool). foreach (f :: Bool -> Bool) -> f b :~: b -> Bool
callback _ p = case p of {}

class Choose (b :: Bool) where
  choose :: Bool -> Bool

instance Choose True where
  choose _ = True

{-# TOTAL method #-}
method :: forall (b :: Bool). Choose b => foreach (x :: Bool) -> choose @b x :~: b -> Bool
method _ p = case p of {}

type family Dom (b :: Bool) where
  Dom True = Bool
  Dom False = Bool

{-# TOTAL castLeft #-}
castLeft :: forall (b :: Bool) (x :: Dom b). Dom b ~ Bool => x :~~: b -> Bool
castLeft p = case p of {}

{-# TOTAL castRight #-}
castRight :: forall (b :: Bool) (x :: Dom b). Dom b ~ Bool => b :~~: x -> Bool
castRight p = case p of {}

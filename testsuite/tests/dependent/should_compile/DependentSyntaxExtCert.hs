{-# LANGUAGE GHC2024, DependentTypes, MultiWayIf, OrPatterns, ViewPatterns,
             LambdaCase, BlockArguments, UnicodeSyntax, RecordWildCards,
             NamedFieldPuns, OverloadedRecordDot, OverloadedLabels,
             RebindableSyntax, NoStarIsType, NoImplicitPrelude,
             ApplicativeDo, QualifiedDo, RecursiveDo, DefaultSignatures,
             DerivingVia, GeneralizedNewtypeDeriving, StandaloneDeriving #-}
module DependentSyntaxExtCert where

import Control.Monad.Fix (mfix)
import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))
import GHC.Matchability (U)
import GHC.OverloadedLabels (IsLabel(..))
import GHC.Records (HasField(getField))
import GHC.TypeLits (Symbol)
import Prelude (Bool(..), Eq(..), Int, Maybe(..), Show(..), Applicative(..),
                Monad(..), fmap, fromInteger, otherwise, ($), (+), (-))
import qualified Prelude as P

data Nat = Z | S Nat
  deriving stock (Eq, Show)

plus :: Nat -> Nat -> Nat
plus Z     n = n
plus (S m) n = S (plus m n)

(*) :: Nat -> Nat -> Nat
Z   * _ = Z
S m * n = plus n (m * n)

ifThenElse :: Bool -> a -> a -> a
ifThenElse True  _ f = f
ifThenElse False t _ = t

type SwapIf :: Bool -> Nat
type SwapIf b = if b then S Z else Z

proofSwapIf :: SwapIf True :~: Z
proofSwapIf = Refl

proofMul :: (Z * n) :~: Z
proofMul = Refl

fMW :: Bool -> Nat
fMW b = if
  | b         -> S Z
  | otherwise -> Z

small :: Nat -> Bool
small (Z; S Z) = True
small _        = False

isZ :: Nat -> Bool
isZ Z = True
isZ _ = False

fView :: Nat -> Nat
fView (isZ -> True) = Z
fView _             = S Z

type TypeLamCases :: Nat %U -> Bool %U -> Nat
type TypeLamCases = \cases
  Z     True  -> S Z
  (S m) _     -> m
  Z     False -> Z

data Vec :: Nat -> Type -> Type where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a
deriving stock instance Eq a => Eq (Vec n a)
deriving stock instance Show a => Show (Vec n a)

newtype WrappedVec n a = MkWrappedVec (Vec (plus Z n) a)
  deriving (Eq, Show) via (Vec n a)

newtype GndVec n a = MkGndVec (Vec (plus Z n) a)
  deriving newtype (Eq)

vheadLam :: ∏ (n :: Nat) → Vec (S n) a → a
vheadLam = \case
  _ -> \case
    VCons x _ -> x

vpairCases :: ∏ (n :: Nat) → Vec n Int → Int
vpairCases = \cases
  Z     VNil        -> 0
  (S _) (VCons x _) -> x

useBlockArg :: ∏ (n :: Nat) → Vec (S n) Int → Int
useBlockArg n v = vheadLam n case v of
  VCons x xs -> VCons (x + 1) xs

data Sized = MkSized
  { sLen :: Nat
  , sVec :: Vec sLen Int
  }

useRecPuns :: Sized -> Nat
useRecPuns MkSized{sLen, sVec = _} = sLen

useRecWild :: Sized -> Sized
useRecWild MkSized{..} = MkSized{..}

useRecDot :: Sized -> Nat
useRecDot s = s.sLen

data Lab (s :: Symbol) = MkLab

instance IsLabel s (Lab s) where
  fromLabel = MkLab

pickLabel :: ∏ (b :: Bool) → Lab (if b then "no" else "yes")
pickLabel True  = #yes
pickLabel False = #no

class DefMeas a where
  defMeas :: a -> Nat
  default defMeas :: a -> Nat
  defMeas _ = S Z

instance DefMeas Bool

useAppDo :: ∏ (n :: Nat) → Maybe (Vec n Int) → Maybe Int
useAppDo n mv = do
  v <- mv
  pure (vpairCases n v)

useQualDo :: ∏ (n :: Nat) → Maybe (Vec n Int) → Maybe Int
useQualDo n mv = P.do
  v <- mv
  P.return (vpairCases n v)

useRecDo :: Maybe (Vec (S Z) Int)
useRecDo = mdo
  let v = VCons 1 VNil
  return v

proofs :: ( fMW True :~: S Z
          , small (S (S n)) :~: False
          , fView (S n) :~: S Z
          , TypeLamCases Z True :~: S Z
          , defMeas True :~: S Z
          )
proofs = (Refl, Refl, Refl, Refl, Refl)

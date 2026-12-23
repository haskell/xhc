{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, DataKinds, GADTs, PolyKinds, StandaloneKindSignatures, TypeFamilies #-}
module TotalityKindPolyIndexNegFail where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (..))
import Data.Void (Void)
import GHC.Exts (Matchability)

-- 1. Unpacking a type-holding data kind into a value field in a negative
--    argument encodes non-termination without recursion.
data Box2 = MkBox2 ([Box2] -> Type)

type UnpackPoly :: forall t. t -> [t] -> Type
data UnpackPoly y ys where
  MkUP :: forall (c :: [Box2] -> Type) (ys :: [Box2]).
          c '[ 'MkBox2 c ] -> UnpackPoly ('MkBox2 c) ys

data RPoly (ys :: [t]) where
  RPolyNil  :: RPoly '[]
  RPolyCons :: (UnpackPoly y '[y] -> Void) -> RPoly ys -> RPoly (y ': ys)

-- 2. Kind-refining container carrying a value of type y.
type BadBox :: forall t. t -> Type
data BadBox y where
  MkBadBox :: forall (a :: Type). a -> BadBox a

data RecBadBox (ys :: [t]) where
  RecBadBoxNil  :: RecBadBox '[]
  RecBadBoxCons :: (BadBox y -> Void) -> RecBadBox ys -> RecBadBox (y ': ys)

-- 3. Higher-order container instantiated with a value-carrying predicate.
type Any :: forall {a} {m :: Matchability}. (a %m -> Type) -> [a] -> Type
data Any p xs where
  Here  :: forall {a} {m :: Matchability} {p :: a %m -> Type} {x :: a} {xs :: [a]}.
           p x -> Any p (x ': xs)
  There :: forall {a} {m :: Matchability} {p :: a %m -> Type} {x :: a} {xs :: [a]}.
           Any p xs -> Any p (x ': xs)

data RecBadAny (ys :: [t]) where
  RecBadAnyNil  :: RecBadAny '[]
  RecBadAnyCons :: (Any BadBox ys -> Void) -> RecBadAny ys -> RecBadAny (y ': ys)

-- 4. Non-positive container in a negative position.
data BadC (y :: t) where
  MkBadC :: (BadC y -> Void) -> BadC y

data RecBadC (ys :: [t]) where
  RecBadCNil  :: RecBadC '[]
  RecBadCCons :: (BadC y -> Void) -> RecBadC ys -> RecBadC (y ': ys)

-- 5. Higher-kinded parameter applied to the datatype in negative position.
data BadHK (f :: Type -> Type) where
  MkBadHK :: (f (BadHK f) -> Void) -> BadHK f

-- 6. Contravariant wrapper used recursively.
data BadNegParam a where
  MkBadNegParam :: (a -> Void) -> BadNegParam a

data BadNegUse where
  MkBadNegUse :: BadNegParam BadNegUse -> BadNegUse

-- 7. Bare existential in negative position.
data BadEx where
  MkBadEx :: forall (y :: Type). (y -> Void) -> BadEx

-- 8. Class constraint mentioning the risky index inside a negative container.
class Cls (y :: t) where
  clsMethod :: Int

data BadDictWrap (y :: t) where
  MkBadDictWrap :: Cls y => BadDictWrap y

data RecBadDict (ys :: [t]) where
  RecBadDictNil  :: RecBadDict '[]
  RecBadDictCons :: (BadDictWrap y -> Void) -> RecBadDict ys -> RecBadDict (y ': ys)

-- 9. Polymorphic parameter swap bypassing naive (TyCon, ho_args) cutoffs.
type Swap :: forall {k1} {k2}. Bool -> k1 -> k2 -> Type
data Swap flag a b where
  SwapStep :: Swap 'False b a -> Swap 'True a b
  SwapUse  :: UnpackPoly b '[b] -> Swap 'False a b

data RecSwap (ys :: [t]) where
  RecSwapNil  :: RecSwap '[]
  RecSwapCons :: (Swap 'True y '() -> Void) -> RecSwap ys -> RecSwap (y ': ys)

-- 10. Type family scrutinizing a non-risky flag parameter across recursion.
type Hide :: forall {k}. Bool -> k -> Type
type family Hide flag x where
  Hide 'True  _ = Void
  Hide 'False x = UnpackPoly x '[x]

type GHide :: forall {k}. Bool -> k -> Type
data GHide flag a where
  GHideStep :: GHide 'False a -> GHide 'True a
  GHideUse  :: Hide flag a -> GHide flag a

data RecHide (ys :: [t]) where
  RecHideNil  :: RecHide '[]
  RecHideCons :: (GHide 'True y -> Void) -> RecHide ys -> RecHide (y ': ys)

-- 11. Polymorphic recursion smuggling a value-carrying Type arg in place of Void.
type Smuggle :: forall {k}. Bool -> k -> Type -> Type
data Smuggle flag x p where
  SmugStep :: Smuggle 'False x (UnpackPoly x '[x]) -> Smuggle 'True x p
  SmugVal  :: p -> Smuggle 'False x p

data RecSmuggle (ys :: [t]) where
  RecSmuggleNil  :: RecSmuggle '[]
  RecSmuggleCons :: (Smuggle 'True y Void -> Void) -> RecSmuggle ys -> RecSmuggle (y ': ys)

-- 12. Existential TyVar equated to a risky parameter via (:~:) or (~).
data Equiv (y :: Type) where
  MkEquiv :: forall (x :: Type) (y :: Type). (x :~: y) -> x -> Equiv y

data EquivC (y :: Type) where
  MkEquivC :: forall (x :: Type) (y :: Type). (x ~ y) => x -> EquivC y

data REquiv (ys :: [Type]) where
  MkREquiv :: (Equiv y -> Void) -> REquiv '[y]

data REquivC (ys :: [Type]) where
  MkREquivC :: (EquivC y -> Void) -> REquivC '[y]

data RDirectEquiv where
  MkRDirectEquiv :: (Equiv RDirectEquiv -> Void) -> RDirectEquiv

-- 13. Function types mentioning risky variables inside negative containers.
data WrapTripleNeg (y :: Type) where
  MkWTN :: (y -> Void) -> WrapTripleNeg y

data RecTripleNeg (ys :: [Type]) where
  RecTripleNegNil  :: RecTripleNeg '[]
  RecTripleNegCons :: (WrapTripleNeg y -> Void) -> RecTripleNeg ys -> RecTripleNeg (y ': ys)

data WrapFunRes (y :: Type) where
  MkWFR :: (Int -> y) -> WrapFunRes y

data RecFunRes (ys :: [Type]) where
  RecFunResNil  :: RecFunRes '[]
  RecFunResCons :: (WrapFunRes y -> Void) -> RecFunRes ys -> RecFunRes (y ': ys)

-- 14. Polymorphic swap and smuggling using strictly positive BadBox helper
--     (proves rejection comes from parametric/concrete cutoff, not helper non-positivity).
type SwapBB :: forall {k1} {k2}. Bool -> k1 -> k2 -> Type
data SwapBB flag a b where
  SwapBBStep :: SwapBB 'False b a -> SwapBB 'True a b
  SwapBBUse  :: BadBox b -> SwapBB 'False a b

data RecSwapBB (ys :: [t]) where
  RecSwapBBNil  :: RecSwapBB '[]
  RecSwapBBCons :: (SwapBB 'True y '() -> Void) -> RecSwapBB ys -> RecSwapBB (y ': ys)

type SmuggleBB :: forall {k}. Bool -> k -> Type -> Type
data SmuggleBB flag x p where
  SmugBBStep :: SmuggleBB 'False x (BadBox x) -> SmuggleBB 'True x p
  SmugBBVal  :: p -> SmuggleBB 'False x p

data RecSmuggleBB (ys :: [t]) where
  RecSmuggleBBNil  :: RecSmuggleBB '[]
  RecSmuggleBBCons :: (SmuggleBB 'True y Void -> Void) -> RecSmuggleBB ys -> RecSmuggleBB (y ': ys)

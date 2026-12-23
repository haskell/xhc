{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Werror=non-total #-}

-- | Regression test: a partially applied self-recursive call whose
-- captured structural argument already strictly decreases is total
-- even when passed to a higher-order mapper that stores the callback
-- in a closure (without a SizeSummary callback entry).
module TotalityPartialAppRec where

import Data.Kind (Type)

data Code
  = CBase
  | CBox Code
  | CWrap Code

data Box (p :: Code -> Type) where
  MkBox :: (forall (x :: Code). () -> p x) -> Box p

data Wrap a = MkWrap a

newtype K a (x :: Code) = MkK a

{-# TOTAL unK #-}
unK :: K a x -> a
unK (MkK a) = a

{-# TOTAL mapBox #-}
mapBox :: (forall (x :: Code). p x -> q x) -> Box p -> Box q
mapBox f (MkBox g) = MkBox (\u -> f (g u))

{-# TOTAL mapWrap #-}
mapWrap :: (a -> b) -> Wrap a -> Wrap b
mapWrap f (MkWrap x) = MkWrap (f x)

-- Higher-rank partial self-application captured by a closure mapper.
{-# TOTAL transformBox #-}
transformBox :: Code -> Box (K Int) -> Box (K Int)
transformBox CBase b = b
transformBox (CBox inner) b = mapBox (transformBoxInner inner) b
transformBox (CWrap inner) b = mapBox (transformBoxInner inner) b

{-# TOTAL transformBoxInner #-}
transformBoxInner :: Code -> K Int x -> K Int x
transformBoxInner CBase v = v
transformBoxInner (CBox inner) (MkK n) =
  case mapBox (transformBoxInner inner) (MkBox (\_ -> MkK n)) of
    MkBox g -> g ()
transformBoxInner (CWrap inner) v =
  case mapWrap (transformBoxInner inner) (MkWrap v) of
    MkWrap r -> r

-- Mutually recursive partially applied self-calls captured by mapWrap/mapBox.
{-# TOTAL ping #-}
ping :: Code -> K Int x -> K Int x
ping CBase v = v
ping (CBox inner) (MkK n) =
  case mapBox (pong inner) (MkBox (\_ -> MkK n)) of
    MkBox g -> g ()
ping (CWrap inner) v =
  case mapWrap (pong inner) (MkWrap v) of
    MkWrap r -> r

{-# TOTAL pong #-}
pong :: Code -> K Int x -> K Int x
pong CBase v = v
pong (CBox inner) v =
  case mapWrap (ping inner) (MkWrap v) of
    MkWrap r -> r
pong (CWrap inner) v = ping inner v

-- Retained-field GADT with late evidence: SizeSummary must extract non-coercion
-- representation value fields through late-evidence constructors so callback
-- forwarding infers a strict subterm bound for mutual recursion whose code
-- argument resets on recursive fixpoint nodes.
data Nat = Z | S Nat
data Elem = ENil | ECons Elem Elem
data ExtOrd = OFin Nat | OInfty

data SListFin (pa :: Elem -> Type) (n :: Nat) (e :: Elem) where
  SLVNil  :: SListFin pa n ENil
  SLVCons :: forall pa n e.
             foreach (m :: Nat) (x :: Elem) (xs :: Elem) ->
             pa x -> SListFin pa m xs -> SListFin pa n e

data SListOrd (pa :: Elem -> Type) (o :: ExtOrd) (e :: Elem) where
  SLVFin   :: SListFin pa n e -> SListOrd pa (OFin n) e
  SLVInfty :: forall pa e. foreach (n :: Nat) -> SListFin pa n e -> SListOrd pa OInfty e

{-# TOTAL mapSListFin #-}
mapSListFin :: (forall (x :: Elem). pa1 x -> pa2 x) -> SListFin pa1 n e -> SListFin pa2 n e
mapSListFin _ SLVNil = SLVNil
mapSListFin fn (SLVCons m x xs rx rxs) = SLVCons m x xs (fn rx) (mapSListFin fn rxs)

{-# TOTAL mapSListOrd #-}
mapSListOrd :: foreach (o :: ExtOrd) -> (forall (x :: Elem). pa1 x -> pa2 x) -> SListOrd pa1 o e -> SListOrd pa2 o e
mapSListOrd (OFin _) fn (SLVFin r) = SLVFin (mapSListFin fn r)
mapSListOrd OInfty fn (SLVInfty n r) = SLVInfty n (mapSListFin fn r)

data MuCode = MCBase | MCList ExtOrd MuCode | MCSelf

data InterpMu (code :: MuCode) (e :: Elem) where
  IMBase :: InterpMu MCBase e
  IMSelf :: MuVal e -> InterpMu MCSelf e
  IMList :: SListOrd (InterpMu inner) o e -> InterpMu (MCList o inner) e

data MuVal (e :: Elem) where
  MkMu :: forall e. foreach (code :: MuCode) -> InterpMu code e -> MuVal e

{-# TOTAL mapInterpMu #-}
mapInterpMu :: foreach (code :: MuCode) -> InterpMu code e -> InterpMu code e
mapInterpMu MCBase IMBase = IMBase
mapInterpMu MCSelf (IMSelf rec) = IMSelf (mapMuVal rec)
mapInterpMu (MCList o inner) (IMList sl) = IMList (mapSListOrd o (mapInterpMu inner) sl)

{-# TOTAL mapMuVal #-}
mapMuVal :: MuVal e -> MuVal e
mapMuVal (MkMu code im) = MkMu code (mapInterpMu code im)

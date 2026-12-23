{-# LANGUAGE DependentTypes, DataKinds, TypeFamilies, GADTs, PolyKinds, UnliftedNewtypes #-}
module NativeNewtypeRetainedRunProv where

import Data.Coerce (coerce)
import Data.Kind (Type)
import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (..))
import GHC.Exts (TYPE, LiftedRep)

data Nat = Zero | Succ Nat deriving (Eq, Show)

plus :: Nat -> Nat -> Nat
plus Zero y = y
plus (Succ x) y = Succ (plus x y)

newtype Wrap = MkWrap Nat
newtype Wrap2 = MkWrap2 Wrap
newtype Id a = MkId a
newtype Poly (a :: TYPE r) = MkPoly a
type WrapSyn = Wrap

tagWrap :: foreach (w :: Wrap) -> Proxy w -> Int
tagWrap _ _ = 42

tagWrap2 :: foreach (w :: Wrap2) -> Proxy w -> Int
tagWrap2 _ _ = 24

tagSyn :: foreach (w :: WrapSyn) -> Proxy w -> Int
tagSyn _ _ = 7

tagId :: forall a. foreach (x :: Id a) -> Proxy x -> Int
tagId _ _ = 9

tagPoly :: foreach (w :: Poly @LiftedRep Nat) -> Proxy w -> Int
tagPoly _ _ = 11

invisWrap :: foreach (w :: Wrap). Proxy w -> Int
invisWrap _ = 13

data Box where
  MkBox :: foreach (w :: Wrap) -> Proxy w -> Box

mkBoxZero :: Box
mkBoxZero = MkBox (MkWrap Zero) Proxy

mkBoxSucc :: Box
mkBoxSucc = MkBox (MkWrap (Succ Zero)) Proxy

data DepRec = MkDepRec
  { recWrap :: Wrap
  , recProxy :: Proxy recWrap
  }

data Tag (w :: Wrap) where
  MkTag :: foreach (w :: Wrap) -> Tag w

mkTagZero :: Tag ('MkWrap 'Zero)
mkTagZero = MkTag (MkWrap Zero)

boxIsSucc :: Box -> Bool
boxIsSucc (MkBox (MkWrap (Succ _)) _) = True
boxIsSucc _ = False

boxToInt :: Box -> Int
boxToInt (MkBox (MkWrap n) _) = case n of
  Zero -> 0
  Succ _ -> 1

boxLazy :: Box -> Int
boxLazy (MkBox (MkWrap _) _) = 99

withCastField :: forall (a :: Type). a :~: Nat -> foreach (x :: a) -> Int
withCastField Refl x = tagWrap2 (MkWrap2 (MkWrap x)) Proxy

opaqueCoerceLet :: foreach (n :: Nat) -> Int
opaqueCoerceLet n =
  let w :: Wrap
      w = coerce n
  in tagWrap w Proxy

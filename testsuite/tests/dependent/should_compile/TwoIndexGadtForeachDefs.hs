{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -fwrite-source-equations -fno-enable-rewrite-rules #-}
module TwoIndexGadtForeachDefs
  ( Nat (..)
  , Thin (..)
  , ThinBox (..)
  , Rel (..)
  , idOnThin (..)
  , okDrop
  , thinProof
  , idRel (..)
  , relProof
  ) where

import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Zero | Succ Nat

data Thin (m :: Nat) (n :: Nat) where
    TNil :: Thin Zero Zero
    TKeep :: Thin m n -> Thin (Succ m) (Succ n)
    TDrop :: Thin m n -> Thin m (Succ n)

data ThinBox (m :: Nat) (n :: Nat) where
    MkThinBox :: foreach (t :: Thin m n) -> Proxy t -> ThinBox m n

idOnThin :: Thin m n -> Thin m n
idOnThin TNil = TNil
idOnThin (TKeep t) = TKeep t
idOnThin (TDrop t) = TDrop t

okDrop :: forall {m :: Nat} {n :: Nat}. foreach (t :: Thin m n) -> Bool
okDrop (TDrop _) = True
okDrop _ = False

thinProof :: forall {m :: Nat} {n :: Nat}. foreach (t :: Thin m n) -> idOnThin t :~: t
thinProof TNil = Refl
thinProof (TKeep _) = Refl
thinProof (TDrop _) = Refl

data Rel (a :: Nat) (b :: Nat) (c :: Nat) where
    RDiag :: Rel a a Zero
    RStep :: Rel a b c -> Rel a b (Succ c)

idRel :: Rel a b c -> Rel a b c
idRel RDiag = RDiag
idRel (RStep r) = RStep r

relProof :: forall {a :: Nat} {b :: Nat} {c :: Nat}. foreach (r :: Rel a b c) -> idRel r :~: r
relProof RDiag = Refl
relProof (RStep _) = Refl

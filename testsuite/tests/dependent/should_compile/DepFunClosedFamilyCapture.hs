{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Regression test for nested foreach binders expanded from a closed type
-- family equation during solver rewriting.
module DepFunClosedFamilyCapture where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data TTy = TNat | TArr TTy TTy

data TTerm = TRec | TApp TTerm TTerm

data SN (e :: TTerm) = MkSN

type family Red (a :: TTy) (e :: TTerm) :: Type where
  Red TNat e = SN e
  Red (TArr a b) f = foreach (x :: TTerm) -> Red a x -> Red b (TApp f x)

redRefl
  :: foreach (a :: TTy)
  -> ( Red (TArr a (TArr (TArr TNat (TArr a a)) (TArr TNat a))) TRec
       :~: Red (TArr a (TArr (TArr TNat (TArr a a)) (TArr TNat a))) TRec
     )
redRefl _ = Refl

useRed
  :: Red (TArr TNat (TArr TNat (TArr TNat TNat))) TRec
  -> SN (TApp (TApp (TApp TRec TRec) TRec) TRec)
useRed r = r TRec MkSN TRec MkSN TRec MkSN

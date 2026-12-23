{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NoListTuplePuns #-}
{-# LANGUAGE OverloadedRecordDot #-}
module LetDotDependent where

import Data.Kind (Type)
import GHC.Records (HasField (..))

data Nat = Z | S Nat

data Vec :: Nat -> Type -> Type where
  VNil :: Vec Z a
  (:>) :: a -> Vec n a -> Vec (S n) a
infixr 5 :>

vlen :: Vec n a -> Int
vlen VNil = 0
vlen (_ :> xs) = 1 + vlen xs

data Inner = MkInner { size :: Nat, letters :: Vec size Char }
data Outer = MkOuter { tag :: Int, inner :: Inner }
data Wrapper = MkWrapper { payload :: Outer }

singleHop :: Outer -> Int
singleHop b = let i = b.inner in vlen i.letters

multiHop :: Wrapper -> Int
multiHop w =
  let o = w.payload
      i = o.inner
  in vlen i.letters

chainedOuter :: Wrapper -> Int
chainedOuter w = let i = w.payload.inner in vlen i.letters

shadowed :: Outer -> Outer -> Int
shadowed b1 b2 =
  let i = b1.inner
  in let i = b2.inner
     in vlen i.letters

data Custom = MkCustom Int

instance HasField "doubled" Custom Int where
  getField (MkCustom x) = x + x

withCustomHasField :: Custom -> Outer -> Int
withCustomHasField c b =
  let i = b.inner
  in c.doubled + vlen i.letters

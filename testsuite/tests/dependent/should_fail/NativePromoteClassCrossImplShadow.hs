{-# LANGUAGE DependentTypes, FlexibleContexts, GADTs, NoListTuplePuns #-}
module NativePromoteClassCrossImplShadow where

import Data.Kind (Type)

data Nat = Z | S Nat

data Vec :: Nat -> Type -> Type where
  VNil :: Vec Z a
  (:>) :: a -> Vec n a -> Vec (S n) a
infixr 5 :>

class Size a where
  size :: a -> Nat

class Size a => BigSize a where
  bigTag :: a -> Nat

instance Size Bool where
  size True = S Z
  size False = Z

data BigWitness a where
  MkBigWitness :: BigSize a => BigWitness a

mkScoped :: forall a. Size a => foreach (x :: a) -> Vec (size x) Char -> Vec (size x) Char
mkScoped _ v = v

acceptSub :: forall a. BigSize a => foreach (x :: a) -> Vec (size x) Char -> Int
acceptSub _ _ = 0

bad :: BigWitness Bool -> Int
bad w =
  (\v -> case w of MkBigWitness -> acceptSub True v)
    (mkScoped True ('a' :> VNil))

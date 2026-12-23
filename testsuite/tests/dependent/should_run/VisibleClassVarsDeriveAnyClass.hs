{-# LANGUAGE ClassMethodHeaders, DefaultSignatures, DeriveAnyClass, DerivingStrategies, FlexibleInstances, KindSignatures, MultiParamTypeClasses, PolyKinds, RequiredTypeArguments, ScopedTypeVariables, StandaloneDeriving, TypeAbstractions, TypeApplications #-}
module Main (main) where

import Data.Kind (Type)

class Reord (a :: Type -> Type) (b :: Type) where
  rmeth @b a :: a b -> String
  default rmeth @b a :: Show (a b) => a b -> String
  rmeth @b a x = show x

newtype Box a = MkBox a
  deriving stock (Show)

deriving anyclass instance Reord Box Int

class TagReord (a :: Type -> Type) (b :: Type) where
  tagReord @b a :: Int
  default tagReord @b a :: (Show (a b), Read b) => Int
  tagReord @b a = 77

data Wrap = MkWrap
  deriving stock (Show, Read)
  deriving anyclass (TagReord Maybe)

main :: IO ()
main = do
  putStrLn (rmeth @Int Box (MkBox (5 :: Int)))
  print (tagReord @Wrap Maybe)

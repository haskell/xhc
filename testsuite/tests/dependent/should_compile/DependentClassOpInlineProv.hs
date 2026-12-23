{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE TypeOperators #-}

module DependentClassOpInlineProv
  ( BaseStep (..)
  , LawfulStep (..)
  , IdBox (..)
  , WrapBox (..)
  , stepTwice
  ) where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (..))

class BaseStep (m :: Type -> Type) where
  baseTag :: m Int -> Int
  baseLaw :: foreach (b :: Bool) -> b :~: b

class BaseStep m => LawfulStep (m :: Type -> Type) where
  stepAdd :: m Int -> Int -> m Int
  stepLaw :: foreach (b :: Bool) -> b :~: b

newtype IdBox a = IdBox a

instance BaseStep IdBox where
  baseTag (IdBox x) = x
  baseLaw True = Refl
  baseLaw False = Refl

instance LawfulStep IdBox where
  stepAdd (IdBox x) d = IdBox (x + d)
  stepLaw True = Refl
  stepLaw False = Refl

newtype WrapBox (m :: Type -> Type) a = WrapBox (m a)

instance BaseStep m => BaseStep (WrapBox m) where
  baseTag (WrapBox mx) = baseTag mx
  baseLaw True = Refl
  baseLaw False = Refl

instance LawfulStep m => LawfulStep (WrapBox m) where
  stepAdd (WrapBox mx) d = WrapBox (stepAdd mx d)
  stepLaw True = Refl
  stepLaw False = Refl

stepTwice :: LawfulStep m => m Int -> Int -> Int
stepTwice mx d = baseTag (stepAdd (stepAdd mx d) d)
{-# INLINABLE stepTwice #-}

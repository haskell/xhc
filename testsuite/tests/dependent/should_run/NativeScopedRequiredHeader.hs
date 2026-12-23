{-# LANGUAGE DependentTypes, FlexibleContexts, RankNTypes, RequiredTypeArguments, RoleAnnotations #-}
module Main where

import Data.Type.Equality ((:~:)(Refl))
import GHC.Exts (withDict)
import NativeScopedRequiredHeaderProvider
import Prelude hiding (last)

type role Tagged nominal
data Tagged (b :: Bool) = Tagged Bool

tag :: foreach (b :: Bool) -> Tagged b
tag b = Tagged @b b

scopedFirst :: forall a. First a Label => foreach (x :: a) -> Tagged (first Label @a x)
scopedFirst x = tag (first Label @a x)
{-# NOINLINE scopedFirst #-}

scopedLast :: forall a. Last a Label => foreach (x :: a) -> Tagged (last @a Label x)
scopedLast x = tag (last @a Label x)
{-# NOINLINE scopedLast #-}

scopedRefl :: forall a. First a Label => foreach (x :: a)
           -> first Label @a x :~: first Label @a x
scopedRefl _ = Refl

viaSuperclass :: forall a. Super a => foreach (x :: a) -> Tagged (first Label @a x)
viaSuperclass x = tag (first Label @a x)

observeFirst :: forall a. First a Label => a -> Bool
observeFirst x = case scopedFirst x of Tagged b -> b

observeLast :: forall a. Last a Label => a -> Bool
observeLast x = case scopedLast x of Tagged b -> b

withFirst :: (Key -> Bool) -> (First Key Label => Bool) -> Bool
withFirst method action = withDict @(First Key Label) @(Key -> Bool) method action
{-# NOINLINE withFirst #-}

withLast :: (Key -> Bool) -> (Last Key Label => Bool) -> Bool
withLast method action = withDict @(Last Key Label) @(Key -> Bool) method action
{-# NOINLINE withLast #-}

main :: IO ()
main =
  print ( withFirst (const False) (observeFirst @Key On)
        , withFirst (const True) (observeFirst @Key On)
        , withLast (const False) (observeLast @Key On)
        , withLast (const True) (observeLast @Key On) )

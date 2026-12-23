{-# LANGUAGE DependentTypes, FlexibleContexts, GADTs, NegativeLiterals, PolyKinds, RequiredTypeArguments #-}
module Main where

import Data.Proxy (Proxy(Proxy))
import GHC.Exts (withDict)
import NativeScopedRigidHeaderProvider

caller :: forall k (a :: k). Poly @k a Label => Proxy a -> (Bool, Bool, Bool)
caller p =
  ( pick Label @k @a p
  , case scoped @k @a (Proxy @a) of Tagged b -> b
  , case scoped (Proxy @a) of Tagged b -> b
  )

fromSuper :: forall k (a :: k). Super @k a => Proxy a -> (Bool, Bool)
fromSuper _ =
  ( case scoped @k @a (Proxy @a) of Tagged b -> b
  , case scoped (Proxy @a) of Tagged b -> b
  )

runBool :: Bool -> (Bool, Bool, Bool)
runBool b = withDict @(Poly @Bool True Label) (const b :: Proxy True -> Bool)
              (caller (Proxy @True))

runOrdering :: Bool -> (Bool, Bool, Bool)
runOrdering b = withDict @(Poly @Ordering LT Label) (const b :: Proxy LT -> Bool)
                  (caller (Proxy @LT))

data Known a b where
  BoolInt :: Known Bool Int

data Evidence a b where
  Evidence :: Convert a b => Evidence a b

{-# NOINLINE evidenceFor #-}
evidenceFor :: forall a b. (a -> b) -> Evidence a b
evidenceFor method = withDict @(Convert a b) method Evidence

refined :: forall a b. Known a b -> Marked (7 :: Int)
refined BoolInt = direct @a @b True

observe :: forall a b. Known a b -> Evidence a b -> a -> b
observe BoolInt Evidence x = case alias @a @b x of Marked y -> y
{-# NOINLINE observe #-}

main :: IO ()
main = do
  print (runBool False, runBool True, runOrdering False, runOrdering True)
  let positive :: Marked (7 :: Int)
      positive = direct @Bool @Int True
      negative :: Marked (-3 :: Int)
      negative = inherited @Bool @Int False
  case (positive, negative) of
    (Marked x, Marked y) -> print (x, y)
  case refined BoolInt of
    Marked n -> print (n, observe BoolInt Evidence True,
      observe BoolInt (evidenceFor (const 42)) True)

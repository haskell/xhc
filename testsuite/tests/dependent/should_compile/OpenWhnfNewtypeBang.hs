{-# LANGUAGE DependentTypes, BangPatterns #-}
module OpenWhnfNewtypeBang where

import Data.Type.Equality ((:~:)(Refl))

data Nat = Z | S Nat

newtype Wrap = MkWrap Nat

constStrict :: Wrap -> Nat
constStrict !(MkWrap _) = Z

wrap :: Nat -> Wrap
wrap x = MkWrap x

unwrap :: Wrap -> Nat
unwrap (MkWrap x) = x

okClosed :: constStrict ('MkWrap Z) :~: Z
okClosed = Refl

okUnwrap :: forall (n :: Nat). unwrap ('MkWrap n) :~: n
okUnwrap = Refl

okWrap :: forall (n :: Nat). wrap n :~: 'MkWrap n
okWrap = Refl

okUnwrapWrap :: forall (n :: Nat). unwrap (wrap n) :~: n
okUnwrapWrap = Refl

roundTrip :: Wrap -> Wrap
roundTrip (MkWrap x) = MkWrap x

okRoundTrip :: forall (w :: Wrap). roundTrip w :~: w
okRoundTrip = Refl

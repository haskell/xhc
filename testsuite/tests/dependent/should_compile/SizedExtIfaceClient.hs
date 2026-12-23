{-# LANGUAGE DependentTypes, SizedTypes, ScopedTypeVariables, TypeApplications, GADTs, MagicHash #-}
module SizedExtIfaceClient where

import GHC.Exts (Int(..), (+#))
import GHC.Size
import SizedExtIfaceProvider

{-# TOTAL addInt #-}
addInt :: Int -> Int -> Int
addInt (I# a) (I# b) = I# (a +# b)

-- Cross-module inductive limit unfolding + TOTAL verification.
{-# TOTAL extLength #-}
extLength :: forall (s :: ExtSize) a. ExtList s a -> Int
extLength ENil         = I# 0#
extLength (ECons _ xs) = addInt (I# 1#) (extLength xs)

-- Cross-module implicit widening (Fin i <=# Infty).
{-# TOTAL widenImported #-}
widenImported :: forall (i :: Size) a. ExtList (Fin i) a -> ExtList Infty a
widenImported xs = xs

-- Cross-module implicit narrowing (Fin i <=# Infty on coinductive ExtStream).
{-# TOTAL narrowImported #-}
narrowImported :: forall (i :: Size) a. ExtStream Infty a -> ExtStream (Fin i) a
narrowImported s = s

-- Cross-module closeCo on imported COINDUCTIVE ExtStream.
{-# TOTAL constStreamAt #-}
constStreamAt :: forall (i :: Size) a. a -> ExtStream (Fin i) a
constStreamAt x = ESStream x (delay @(Fin i) (\ @j -> constStreamAt @j x))

{-# TOTAL constStreamInf #-}
constStreamInf :: forall a. a -> ExtStream Infty a
constStreamInf x = closeCo @(\t -> ExtStream t a) (\ @i -> constStreamAt @i x)

-- Cross-module imported Productive verdict on ExtStream Infty.
{-# TOTAL extTailTwice #-}
extTailTwice :: forall a. ExtStream Infty a -> ExtStream Infty a
extTailTwice s = extTailInf (extTailInf s)

-- Cross-module PMC contradiction at Fin Size0.
{-# TOTAL extZeroNil #-}
extZeroNil :: forall a. ExtList (Fin Size0) a -> Int
extZeroNil ENil = I# 0#

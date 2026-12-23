{-# LANGUAGE DependentTypes #-}
module NestedCaller (earlier (..), known (..), computed (..), ordered (..),
                     soleDirect (..), soleComputed (..), soleGhostDirect (..), soleGhostComputed (..)) where

import NestedProvider (Indexed, Ix, Out, flipBit (..), invert (..), pickIndexed (..), pickPhantom (..),
                       produce (..), producePair (..), seed (..))

earlier :: foreach (b :: Bool) -> Ix b -> Out b
earlier b x = produce @b x

known :: foreach (b :: Bool) -> Ix b -> Out b
known b x = produce @b (seed @b x)

computed :: foreach (b :: Bool) -> Ix b -> Out b
computed b x = produce @b (seed @b (invert @b x))

ordered :: foreach (b :: Bool) -> Ix b -> Ix b -> Out b
ordered b x y = producePair @b (seed @b x) (seed @b y)

soleDirect :: foreach (b :: Bool) -> Indexed b
soleDirect b = pickIndexed b b

soleComputed :: foreach (b :: Bool) -> Indexed b
soleComputed b = pickIndexed b (flipBit b)

soleGhostDirect :: foreach (b :: Bool) -> Out b
soleGhostDirect b = pickPhantom b b

soleGhostComputed :: foreach (b :: Bool) -> Out b
soleGhostComputed b = pickPhantom b (flipBit b)

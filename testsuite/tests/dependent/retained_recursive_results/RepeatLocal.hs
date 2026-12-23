{-# LANGUAGE DependentTypes #-}
module RepeatLocal where

import Data.Type.Equality ((:~:) (Refl))
import RepeatProvider (N (..), Vec (..), repeatVec (..))

tagOf :: Vec N n -> N
tagOf VNil = Z
tagOf (VCons _ value _) = value

plusIndex :: N -> N -> N
plusIndex Z y = y
plusIndex (S tag child) y = S tag (plusIndex child y)

type Selector = foreach (n :: N) -> Vec N n
type Builder = foreach (n :: N) -> foreach (xs :: Vec N n) -> Vec N (plusIndex n (tagOf xs))

seed :: Selector
seed n = repeatVec n (S Z (S Z Z))

build, specified, incorrect :: Builder
build n xs = repeatVec (plusIndex n (tagOf xs)) (tagOf xs)
specified n xs = repeatVec (plusIndex n (tagOf xs)) (tagOf xs)
incorrect n xs = repeatVec (plusIndex n (tagOf xs)) Z

first :: foreach (n :: N) -> Vec N (plusIndex n (tagOf (seed n)))
first n = build n (seed n)

seedEquation :: foreach (n :: N) ->
                seed (S Z n) :~: VCons Z (S Z (S Z Z)) (repeatVec n (S Z (S Z Z)))
seedEquation _ = Refl

localEquation :: foreach (n :: N) -> first n :~: specified n (seed n)
localEquation _ = Refl

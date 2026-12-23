{-# LANGUAGE CPP, DependentTypes, LambdaCase, NoListTuplePuns, TypeFamilies #-}
module NativePromotedSugarWrong where

import Data.Type.Equality ((:~:)(Refl))
#if defined(WRONG_RIGHT)
import GHC.TypeNats (Nat)
#endif

#if defined(WRONG_IF)
wrong :: (if False then False else True) :~: False
#elif defined(WRONG_LEFT)
wrong :: ((True :) [False]) :~: [False,False]
#elif defined(WRONG_RIGHT)
wrong :: ((+ 1) (2 :: Nat)) :~: 4
#elif defined(WRONG_CASE)
wrong :: ((\case { True -> False; False -> True }) False) :~: False
#elif defined(WRONG_CASES)
wrong :: ((\cases { True x -> x; False _ -> False }) True True) :~: False
#elif defined(WRONG_ORDERED_CASES)
-- A mismatch in column two cannot skip an unknown earlier match.
type family Blocked :: Bool
wrong :: ((\cases { True False -> True; _ True -> False; _ _ -> False }) Blocked True) :~: False
#elif defined(WRONG_CASE_ARITY)
wrong :: ((\cases { True x -> x; False -> False }) True True) :~: True
#else
#error Select a failing form
#endif
wrong = Refl

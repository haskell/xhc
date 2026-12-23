{-# LANGUAGE DependentTypes #-}
module NativeExistentialCallCaseReject where

import Data.Type.Equality ((:~:)(Refl))
import NativeExistentialCallCaseProv (Nat(..), Choice(..), Package(..), seal (..), advance (..))

callWithArrowResult
  :: forall {xs} (x :: Nat). foreach (c :: Choice xs) -> () ->
     seal (Next c :: Choice (x : xs)) :~: (advance (seal c) :: Package (x : xs))
callWithArrowResult c = case seal c of
  Box _ _ -> \() -> Refl

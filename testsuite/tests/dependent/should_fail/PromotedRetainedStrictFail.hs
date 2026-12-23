{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
module PromotedRetainedStrictFail where

import Data.Proxy (Proxy)

data Nat = Z | S Nat

data StrictWrap (n :: Nat) where
  MkStrictWrap :: foreach (n :: Nat) -> !Int -> StrictWrap n

type Bad = Proxy ('MkStrictWrap 'Z 1)

{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE NoListTuplePuns #-}
{-# LANGUAGE TypeFamilies #-}
module DataFamilyDepMatchWrongBranch where

import Data.Kind (Type)

data family DF a
data instance DF Bool = DFT | DFF

type family G (x :: DF Bool) :: Type where
  G DFT = Int
  G DFF = Bool

bad :: foreach (x :: DF Bool) -> G x -> String
bad x v = case x of
  DFT -> show (not v)
  DFF -> show (not v)

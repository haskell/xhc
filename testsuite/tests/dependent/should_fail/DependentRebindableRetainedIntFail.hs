{-# LANGUAGE GHC2024, DependentTypes, RebindableSyntax #-}
module DependentRebindableRetainedIntFail where

import Data.Proxy (Proxy(..))
import Prelude hiding (fromInteger)
import qualified Prelude as P

fromInteger :: P.Integer -> Int
fromInteger n = P.fromInteger n + 1

useInt :: foreach (k :: Int) -> Proxy k -> Int
useInt k _ = k

bad :: Int
bad = useInt 5 (Proxy @5)

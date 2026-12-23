{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}

module TotalityPluginClient (crossModCaller, usePluginProof) where

import Data.Type.Equality ((:~:)(..))
import TotalityPluginProv

-- Cross-module caller compiled WITHOUT any plugin: inherits PluginTotalityProv from .hi.
{-# TOTAL crossModCaller #-}
crossModCaller :: Int -> Int
crossModCaller n = nonSctGcd n

-- Must erase pluginProof call under -ferase-total-proofs and retain it under -fno-erase-total-proofs.
usePluginProof :: foreach (n :: Nat) -> Vec Int (Plus n 'Zero) -> Vec Int n
usePluginProof n v = case pluginProof n of Refl -> v

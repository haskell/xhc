{-# LANGUAGE DependentTypes #-}

module TotalityPluginBottom where

-- Unconditional bottom WITHOUT a PARTIAL pragma: must be classified as NotTotal
-- and must never be dispatched to totalityCheckPlugin.
uncondBottom :: Int -> Int
uncondBottom _ = error "always bottom"

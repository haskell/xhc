{-# LANGUAGE DependentTypes #-}

module TotalityPluginEmptyProv where

{-# TOTAL nonSctGcd #-}
nonSctGcd :: Int -> Int
nonSctGcd n
  | n <= 0    = 0
  | otherwise = nonSctGcd (n - 1)

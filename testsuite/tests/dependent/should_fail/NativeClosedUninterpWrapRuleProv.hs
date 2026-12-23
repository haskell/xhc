{-# LANGUAGE DependentTypes #-}
module NativeClosedUninterpWrapRuleProv (userFn (..)) where

import Data.Char (isUpper)

{-# NOINLINE userFn #-}
userFn :: Bool -> Bool
userFn b = isUpper (if b then 'A' else 'a')

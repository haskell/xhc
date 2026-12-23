{-# LANGUAGE DependentTypes #-}
module NativeClosedUninterpGivenProv
  ( openUpper (..)
  , secretUpper
  , ruledUpper (..)
  , boomUpper (..)
  ) where

import Data.Char (toUpper)

{-# NOINLINE openUpper #-}
openUpper :: Char -> Char
openUpper = toUpper

{-# NOINLINE secretUpper #-}
secretUpper :: Char -> Char
secretUpper = toUpper

{-# NOINLINE ruledUpper #-}
ruledUpper :: Char -> Char
ruledUpper = toUpper

{-# RULES "lie" ruledUpper 'q' = 'X' #-}

{-# NOINLINE boomUpper #-}
boomUpper :: Char -> Char
boomUpper _ = error "boom"

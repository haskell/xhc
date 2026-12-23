{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE PatternSynonyms #-}

-- Regression tests for totality coverage soundness:
-- 1. ListPat with COMPLETE pragmas must not bypass totality.
-- 2. Refutable BindStmt under ApplicativeDo + COMPLETE must not bypass totality.
-- 3. LINE pragmas redirecting an incomplete pattern span into another binding
--    must not bypass totality.
module TotalitySoundnessBypassesFail where

import Data.Functor.Identity (Identity (..), runIdentity)

pattern One :: a -> [a]
pattern One x = [x]
{-# COMPLETE One #-}

{-# TOTAL boomList #-}
boomList :: [Int] -> Int
boomList [x] = x

data D = A | B
pattern PA :: D
pattern PA = A
{-# COMPLETE PA #-}

{-# TOTAL boomAppDo #-}
boomAppDo :: D -> Int
boomAppDo d = runIdentity $ do
  PA <- Identity d
  _  <- Identity ()
  pure 42

good :: Int -> Int
good x =
  x

{-# TOTAL boomLine #-}
boomLine :: Bool -> Int
boomLine
{-# LINE 35 "TotalitySoundnessBypassesFail.hs" #-}
  True = 1

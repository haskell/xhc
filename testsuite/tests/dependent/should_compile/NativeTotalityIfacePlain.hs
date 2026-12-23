-- An ordinary module: it records no verdicts unless asked to.
module NativeTotalityIfacePlain where

data T = A | B deriving (Eq, Show)

data R = R { rx :: Int, ry :: T }

class C a where
  op :: a -> a
  op = id

instance C T where
  op A = B
  op B = A

flipT :: T -> T
flipT = op

{-# INLINE sumR #-}
sumR :: [R] -> Int
sumR = foldr (\r acc -> rx r + acc) 0

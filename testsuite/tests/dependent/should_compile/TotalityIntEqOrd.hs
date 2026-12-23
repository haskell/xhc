{-# LANGUAGE DependentTypes, MagicHash #-}

-- Primitive comparison wrappers (isTrue# / tagToEnum# @Bool on pure total
-- comparison primops) and base Eq/Ord instances for Int and Bool are total.
module TotalityIntEqOrd where

import GHC.Exts (Int#, (==#), (<#), isTrue#, tagToEnum#)

{-# TOTAL eqIntWrap #-}
eqIntWrap :: Int -> Int -> Bool
eqIntWrap x y = x == y

{-# TOTAL ltIntWrap #-}
ltIntWrap :: Int -> Int -> Bool
ltIntWrap x y = x < y

{-# TOTAL gtIntWrap #-}
gtIntWrap :: Int -> Int -> Bool
gtIntWrap x y = x > y

{-# TOTAL cmpIntWrap #-}
cmpIntWrap :: Int -> Int -> Ordering
cmpIntWrap x y = compare x y

{-# TOTAL eqBoolWrap #-}
eqBoolWrap :: Bool -> Bool -> Bool
eqBoolWrap a b = a == b

{-# TOTAL isTrueCmp #-}
isTrueCmp :: Int# -> Int# -> Bool
isTrueCmp x y = isTrue# (x ==# y)

{-# TOTAL tagToEnumCmp #-}
tagToEnumCmp :: Int# -> Int# -> Bool
tagToEnumCmp x y = tagToEnum# (x <# y)

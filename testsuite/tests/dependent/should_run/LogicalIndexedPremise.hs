{-# LANGUAGE DependentTypes, LinearTypes, MagicHash #-}

module Main (main, first, second) where

import LogicalIndexedPremiseProvider

value :: (Ur a, b) -> a
value (Ur x, _) = x

first :: MArr (Succ Zero) a %1 -> (Ur a, MArr (Succ Zero) a)
first m = readAt LtZero (UnsafeIdx 0#) m

-- Only the proof fixes k here. The type checker must use it.
second :: MArr (Succ (Succ Zero)) a %1 -> (Ur a, MArr (Succ (Succ Zero)) a)
second m = readAt (LtSucc LtZero) (UnsafeIdx 1#) m

forwarded :: MArr (Succ (Succ Zero)) a %1 -> (Ur a, MArr (Succ (Succ Zero)) a)
forwarded m = forward LtZero (UnsafeIdx 0#) m

next :: MArr (Succ (Succ Zero)) a %1 -> (Ur a, MArr (Succ (Succ Zero)) a)
next m = readNext LtZero (UnsafeIdx 1#) m

refine :: MArr (Succ (Succ Zero)) a %1 -> (Ur a, MArr (Succ (Succ Zero)) a)
refine m = refined (LtSucc LtZero) (UnsafeIdx 1#) m

-- One shared proof in a loop. At -O2 it floats out of the function.
total :: Int -> Int -> Int
total 0 acc = acc
total i acc = total (i - 1) (acc + value (second (newArr ())))
{-# NOINLINE total #-}

main :: IO ()
main = do
  print (value (second (newArr ())), value (forwarded (newArr ())))
  print (value (next (newArr ())), value (refine (newArr ())))
  print (strictDepth SZero, strictNext (SSucc (SSucc SZero)))
  print (value (readGiven (UnsafeIdx 0#) (newArr ())))
  print (givenIndexFirst (UnsafeIdx 0#), givenProofFirst (UnsafeIdx 0#))
  print (ignoreProof LtZero, ignoreProof (LtSucc (LtSucc LtZero)))
  print (total 1000 0)

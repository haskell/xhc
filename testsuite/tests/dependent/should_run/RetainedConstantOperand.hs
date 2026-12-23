{-# LANGUAGE DependentTypes #-}
-- The result type of checkP mentions its operands. After GHC inlines accepts, the operand
-- is a constant of this module. The operand and the type of the case binder must keep the
-- same name for it. See Note [Keep index trees in retained arguments] in
-- GHC.Core.Opt.Simplify.Iteration.
module Main (main, shown) where

import RetainedConstantOperandLib

zero, one, imported, lastPhase, afterLast, shown :: N
zero = Z
one = S zero
imported = plain
lastPhase = late
afterLast = S lastPhase
shown = late

accepts :: N -> N -> Bool
accepts k d = case checkP k d of
  Just _ -> True
  Nothing -> False

-- The proof and the case binder are used again.
depth :: N -> N -> Int
depth k d = case checkP k d of
  r@(Just p) -> size p + maybe 0 size r
  Nothing -> -1

size :: P k n -> Int
size PZ = 1
size (PS p) = 1 + size p

main :: IO ()
main = do
  print [accepts one zero, accepts one one, accepts zero one, accepts one imported]
  print [accepts afterLast lastPhase, accepts lastPhase afterLast, accepts afterLast shown]
  print [accepts (S lastPhase) lastPhase, accepts one (S lastPhase), accepts (S (S shown)) (S zero)]
  print [depth one zero, depth one one, depth zero one, depth afterLast lastPhase, depth afterLast afterLast]

{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE NoListTuplePuns #-}

-- Check that the Simplifier does not float a retained argument out of a
-- dependent call in a way that violates Core Lint.
module SimplifierFloatRetainedArgLint (f) where

data B = T | F

data P (b :: B) where
    PT :: P T
    PF :: P F

data Q (b :: B) where
    QT :: Q T
    QF :: Q F

flipB :: B -> B
flipB T = F
flipB F = T

{-# NOINLINE use #-}
use :: foreach (x :: B) -> P x -> P x
use _ PT = PT
use _ PF = PF

mkP :: Q b -> P (flipB b)
mkP QT = PF
mkP QF = PT

f :: foreach (b :: B) -> Q b -> P (flipB b)
f b q = use (flipB b) (mkP q)

{-# LANGUAGE DependentTypes #-}

module NativeTotalityCoverageFail where

data Nat = Zero | Succ Nat

data T = A | B
{-# COMPLETE A #-}

-- A COMPLETE pragma is not evidence: f fails on B.
f :: T -> Nat
f A = Zero

data S = SA { fa :: Nat } | SB

-- The record update fails on SB, and so does the field selector fa.
upd :: S -> S
upd s = s { fa = Zero }

-- Control: a covered match.
h :: S -> Nat
h (SA n) = n
h SB     = Zero

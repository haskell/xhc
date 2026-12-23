{-# LANGUAGE CPP, LogicalTypes #-}
#if defined(LOCAL_RULE) || defined(LOCAL_LOOP_RULE) || defined(LOCAL_PLAIN_RULE)
{-# OPTIONS_GHC -Wno-orphans -Wno-inline-rule-shadowing #-}
#endif
module Main (main) where

import GHC.TerminationMode (L)
import SystemDENamedLogicalResultProvider
  ( Nat(..), Pair(..), isZero, ignoreLogical, firstOfPair
  , copy, copyPlain, etaSucc, stepNat, pairPlain, noinlineCopy
#ifdef WITHHELD
  , withheldCopy
#endif
#ifdef OPAQUE
  , opaqueCopy
#endif
#ifdef RECURSIVE
  , recCopy
#endif
#ifdef PARTIAL_BODY
  , partialCopy
#endif
#ifdef INCOMPLETE_BODY
  , incompleteCopy
#endif
#ifdef INDIRECT_CALL
  , indirectCopy
#endif
#ifdef IMPORTED_RULE
  , ruleTarget
#endif
  )
#ifdef IMPORTED_RULE
import SystemDENamedLogicalResultRule ()
#endif

forward :: Nat %L -> Bool
forward n = isZero (copy n)

localCopy :: Nat %L -> Nat
localCopy n = Succ n

#ifdef WITHHELD
bad :: Bool
bad = isZero (withheldCopy Zero)
#endif
#ifdef OPAQUE
bad :: Bool
bad = isZero (opaqueCopy Zero)
#endif
#ifdef RECURSIVE
bad :: Bool
bad = isZero (recCopy Zero)
#endif
#ifdef PARTIAL_BODY
bad :: Bool
bad = isZero (partialCopy Zero)
#endif
#ifdef INCOMPLETE_BODY
bad :: Bool
bad = isZero (incompleteCopy (Succ Zero))
#endif
#ifdef INDIRECT_CALL
bad :: Bool
bad = isZero (indirectCopy Zero)
#endif
#ifdef PROGRAMMATIC_ARG
bad :: Nat -> Bool
bad p = isZero (copyPlain p)
#endif
#ifdef LOCAL_FN
bad :: Bool
bad = isZero (localCopy Zero)
#endif
#ifdef IMPORTED_RULE
bad :: Bool
bad = isZero (ruleTarget Zero)
#endif
#ifdef LOCAL_RULE
{-# RULES "local/noinlineCopy" noinlineCopy Zero = error "rewritten" #-}
bad :: Bool
bad = isZero (noinlineCopy Zero)
#endif
#ifdef LOCAL_LOOP_RULE
{-# RULES "loop/noinlineCopy" noinlineCopy Zero = noinlineCopy Zero #-}
bad :: Bool
bad = isZero (noinlineCopy Zero)
#endif
#ifdef LOCAL_PLAIN_RULE
{-# RULES "local/copyPlain" forall x. copyPlain x = error "rewritten" #-}
bad :: Bool
bad = isZero (copyPlain Zero)
#endif

main :: IO ()
main = do
  print
    ( isZero (copy Zero)
    , isZero (copyPlain Zero)
    , isZero (etaSucc Zero)
    , isZero (stepNat Zero)
    , isZero (stepNat (Succ Zero))
    , isZero (noinlineCopy Zero)
    , firstOfPair (pairPlain Zero (copy Zero))
    , isZero (let y = copy Zero in y)
    , isZero (case copy Zero of Zero -> Zero; Succ k -> k)
    , forward Zero
    )
  print
    ( ignoreLogical (noinlineCopy Zero)
    , case copyPlain (error "lazy arg") of Succ _ -> True; Zero -> False
    , case pairPlain Zero (error "lazy field") of Pair Zero _ -> True; _ -> False
    )

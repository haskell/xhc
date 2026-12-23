{-# LANGUAGE CPP, DependentTypes #-}
module SystemDELogicalLetClient where

import SystemDELogicalStructuralCase (Nat(..), isZero)

accepted :: Bool
accepted = isZero (let one = Succ Zero; alias = one in alias)

applied :: Bool
applied = isZero ((\x -> Succ x) Zero)

#ifdef LAMBDA_ARGUMENT
bad :: Nat -> Bool
bad p = isZero ((\_x -> Zero) p)
#endif
#ifdef LAMBDA_BODY
bad :: Nat -> Bool
bad p = isZero ((\_x -> p) Zero)
#endif
#ifdef UNKNOWN_FUNCTION
bad :: (Nat -> Nat) -> Bool
bad f = isZero (f Zero)
#endif

#ifdef UNUSED_PROGRAMMATIC
bad :: Nat -> Bool
bad p = isZero (let unused = p in Zero)
#endif
#ifdef SHADOWED_LET
bad :: Nat -> Bool
bad p = isZero (let n = Zero in let n = p in n)
#endif
#ifdef RECURSIVE_LET
bad :: Bool
bad = isZero (let infinite = Succ infinite in infinite)
#endif
#ifdef PARTIAL_FIELD_LET
bad :: Nat -> Bool
bad p = isZero (let partial = Succ p in partial)
#endif

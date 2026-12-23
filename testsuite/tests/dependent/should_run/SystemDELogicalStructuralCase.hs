{-# LANGUAGE CPP, DependentTypes, LogicalTypes #-}
module SystemDELogicalStructuralCase (main, Nat(..), isZero, accept) where

import GHC.TerminationMode (L)

data Nat = Zero | Succ Nat

{-# NOINLINE isZero #-}
isZero :: Nat %L -> Bool
isZero n = case n of
  Zero -> True
  Succ _ -> False

{-# NOINLINE predIsZero #-}
predIsZero :: Nat %L -> Bool
predIsZero n = isZero (case n of
  Succ k -> k
  Zero -> Zero)

shadowedField :: Nat -> Nat %L -> Bool
shadowedField field n = isZero (case n of
  Zero -> Zero
  Succ field -> field)

ignore :: Nat -> Bool
ignore _ = True

#ifdef MISSING
bad :: Nat %L -> Bool
bad n = isZero (case n of Succ k -> k)
#endif
#ifdef PROGRAMMATIC_SCRUTINEE
bad :: Nat -> Bool
bad n = isZero (case n of Zero -> Zero; Succ k -> k)
#endif
#ifdef PROGRAMMATIC_FIELD
bad :: Nat -> Nat %L -> Bool
bad field n = isZero (case n of Zero -> Succ field; Succ k -> k)
#endif
#ifdef BOTTOM_FIELD
bad :: Nat %L -> Bool
bad n = isZero (case n of Zero -> Succ undefined; Succ k -> k)
#endif
#ifdef LAZY_PATTERN
bad :: Nat %L -> Bool
bad n = isZero (case n of Zero -> Zero; ~(Succ k) -> k)
#endif
#ifdef NESTED_PATTERN
bad :: Nat %L -> Bool
bad n = isZero (case n of Zero -> Zero; Succ Zero -> Zero; Succ (Succ k) -> k)
#endif

shared :: Nat %L -> Bool
shared n = isZero (let one = Succ n; alias = one in alias)

differentDomain :: Nat %L -> Bool
differentDomain n = isZero (let choose = True in if choose then n else Succ n)

scoped :: Nat %L -> Bool
scoped n = isZero (case n of
  Zero -> Zero
  Succ k -> let outer = k in let k = Succ outer in k)

applyCase :: Nat %L -> Bool
applyCase n = isZero ((\x -> case x of Zero -> Succ Zero; Succ k -> k) n)

main :: IO ()
main = do
  print (predIsZero Zero, predIsZero (Succ Zero), predIsZero (Succ (Succ Zero)),
              shadowedField undefined (Succ Zero),
              ignore (case undefined of Zero -> Zero; Succ k -> k))
  print (shared Zero, differentDomain Zero, scoped (Succ Zero))
  print (applyCase Zero, applyCase (Succ Zero))

{-# NOINLINE accept #-}
accept :: Bool %L -> Bool
accept b = b

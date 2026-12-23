{-# LANGUAGE CPP, DependentTypes, LogicalTypes #-}
module Main (main) where

import Control.Exception (ErrorCall, evaluate, try)
import GHC.TerminationMode (L)
import SystemDELogicalStructuralCase (Nat(..), accept, isZero)

constructorCase :: Bool
constructorCase = accept (case Just True of Nothing -> False; Just b -> b)

conditionalCase :: Bool %L -> Bool
conditionalCase flag = accept (case if flag then Nothing else Just True of
  Nothing -> False
  _ -> True)

fieldCase :: Bool %L -> Bool
fieldCase flag = accept (case if flag then Just flag else Just True of
  Just field -> field
  _ -> False)

wildcardCase :: Bool
wildcardCase = accept (case Just True of _ -> False)

appliedAbstraction :: Nat %L -> Bool
appliedAbstraction n = isZero ((\n same -> if same then n else Succ n) n True)

partialResult :: Nat
partialResult = (\_x _y -> Succ (error "lazy field")) Zero True

named :: Nat %L -> Nat
named n = n

#ifdef ABSTRACTION_ARGUMENT
bad :: Bool -> Bool
bad flag = isZero ((\n _flag -> n) Zero flag)
#endif
#ifdef ABSTRACTION_BODY
bad :: Bool
bad = isZero ((\_x _y -> Succ (error "lazy field")) Zero True)
#endif
#ifdef ABSTRACTION_NAMED
bad :: Bool
bad = isZero (named Zero)
#endif

#ifdef STATIC_BOOL_ARGUMENT
#define acceptCase (id accept)
#else
#define acceptCase accept
#endif

#ifdef CASE_PROGRAMMATIC
bad :: Bool -> Bool
bad flag = acceptCase (case Just flag of _ -> True)
#endif
#ifdef CASE_BOTTOM
bad :: Bool
bad = acceptCase (case Just (if True then True else undefined) of _ -> True)
#endif
#ifdef CASE_MISSING
bad :: Bool
bad = acceptCase (case Just True of Nothing -> False)
#endif
#ifdef CASE_DUPLICATE
bad :: Bool
bad = acceptCase (case Just True of Just b -> b; Just _ -> True; _ -> False)
#endif
#ifdef CASE_EARLY_DEFAULT
bad :: Bool
bad = acceptCase (case Just True of _ -> True; Nothing -> False)
#endif
#ifdef CASE_FALLBACK
bad :: Bool
bad = acceptCase (case Just True of Just b -> b; _ -> undefined)
#endif
#ifdef CASE_GUARD
bad :: Bool
bad = acceptCase (case Just True of Just b | True -> b; _ -> False)
#endif

main :: IO ()
main = do
  print (constructorCase, conditionalCase True, conditionalCase False,
         fieldCase False, wildcardCase,
         case (undefined :: Maybe Bool) of _ -> True)
  field <- try (evaluate (case partialResult of Succ n -> n; Zero -> Zero))
             :: IO (Either ErrorCall Nat)
  print (appliedAbstraction Zero, appliedAbstraction (Succ Zero),
         case partialResult of Succ _ -> True; Zero -> False,
         either (const True) (const False) field)

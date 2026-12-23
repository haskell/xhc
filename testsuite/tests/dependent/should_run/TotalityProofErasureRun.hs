{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE EmptyCase #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -Wno-inaccessible-code -Wno-overlapping-patterns #-}

module Main where

import Control.Exception (SomeException, catch, evaluate)
import Data.Kind (Type)
import Data.Type.Equality ((:~:)(..))

data Nat = Zero | Succ Nat

data Void

data List a = Nil | Cons a (List a)

plus :: Nat -> Nat -> Nat
plus Zero     m = m
plus (Succ k) m = Succ (plus k m)

data Vec (a :: Type) (n :: Nat) where
  VNil  :: Vec a Zero
  VCons :: a -> Vec a n -> Vec a (Succ n)

type family Choose (b :: Bool) :: Type where
  Choose True  = Int
  Choose False = Bool

type family ListRes (xs :: List a) :: Type where
  ListRes Nil        = Int
  ListRes (Cons _ _) = Bool

-- Proven total with hereditarily inhabited argument Nat: MUST be erased at -O2.
{-# NOINLINE plusZeroR #-}
{-# TOTAL plusZeroR #-}
plusZeroR :: foreach (n :: Nat) -> plus n Zero :~: n
plusZeroR Zero     = Refl
plusZeroR (Succ k) = case plusZeroR k of Refl -> Refl

{-# NOINLINE useProof #-}
useProof :: foreach (n :: Nat) -> Vec Int (plus n Zero) -> Vec Int n
useProof n v = case plusZeroR n of Refl -> v

{-# NOINLINE testCaseErased #-}
testCaseErased :: Nat -> Int
testCaseErased n = case plusZeroR n of Refl -> 42

{-# NOINLINE forceProof #-}
forceProof :: (a :~: b) -> String
forceProof Refl = "value-erased"

{-# NOINLINE testValueErased #-}
testValueErased :: Nat -> String
testValueErased n = forceProof (plusZeroR n)

-- Partial proof: MUST NOT be erased.
{-# NOINLINE partialProof #-}
{-# PARTIAL partialProof #-}
partialProof :: foreach (n :: Nat) -> plus n Zero :~: n
partialProof Zero     = error "partial"
partialProof (Succ k) = case partialProof k of Refl -> Refl

{-# NOINLINE usePartial #-}
usePartial :: Nat -> Int
usePartial n = case partialProof n of Refl -> 1

-- TERMINATING-assumed proof: MUST NOT be erased.
{-# NOINLINE termProof #-}
{-# TERMINATING termProof #-}
termProof :: foreach (n :: Nat) -> plus n Zero :~: n
termProof Zero     = error "terminating"
termProof (Succ k) = case termProof k of Refl -> Refl

{-# NOINLINE useTerm #-}
useTerm :: Nat -> Int
useTerm n = case termProof n of Refl -> 2

-- Unproven non-total proof: MUST NOT be erased.
{-# NOINLINE unprovenProof #-}
unprovenProof :: foreach (n :: Nat) -> plus n Zero :~: n
unprovenProof Zero     = error "unproven"
unprovenProof (Succ k) = case unprovenProof k of Refl -> Refl

{-# NOINLINE useUnproven #-}
useUnproven :: Nat -> Int
useUnproven n = case unprovenProof n of Refl -> 3

-- Total proof with GADT argument (uninhabited for Int :~: Bool): MUST NOT be erased.
{-# NOINLINE symEq #-}
{-# TOTAL symEq #-}
symEq :: (a :~: b) -> (b :~: a)
symEq Refl = Refl

{-# NOINLINE exploitSym #-}
exploitSym :: (Int :~: Bool) -> Int -> Bool
exploitSym eq x = case symEq eq of Refl -> x

-- Total proof with uninhabited function argument: MUST NOT be erased.
{-# NOINLINE trickyEq #-}
{-# TOTAL trickyEq #-}
trickyEq :: foreach (b :: Bool) -> (b :~: False -> Void) -> Choose b :~: Int
trickyEq True  _ = Refl
trickyEq False f = case f Refl of {}

{-# NOINLINE exploitTricky #-}
exploitTricky :: (False :~: False -> Void) -> Bool -> Int
exploitTricky f x = case trickyEq False f of Refl -> x

-- Total proof with non-hereditarily-inhabited List Void argument: MUST NOT be erased.
{-# NOINLINE listVoidEq #-}
{-# TOTAL listVoidEq #-}
listVoidEq :: foreach (xs :: List Void) -> ListRes xs :~: Int
listVoidEq Nil        = Refl
listVoidEq (Cons v _) = case v of {}

{-# NOINLINE exploitListVoid #-}
exploitListVoid :: List Void -> Bool -> Int
exploitListVoid xs x = case listVoidEq xs of
  Refl ->
    case xs of
      Nil        -> 0
      Cons _ _   -> x

-- Vacuous total proof on Void: MUST NOT be erased.
{-# NOINLINE absurdEq #-}
{-# TOTAL absurdEq #-}
absurdEq :: Void -> Int :~: Bool
absurdEq v = case v of {}

{-# NOINLINE exploitAbsurd #-}
exploitAbsurd :: Void -> Int -> Bool
exploitAbsurd v x = case absurdEq v of Refl -> x

-- Auto-unpacked strict proof field !(a :~: b): MUST NOT be erased.
data Wrapper a b = Wrapper !(a :~: b)

{-# NOINLINE unwrapEq #-}
{-# TOTAL unwrapEq #-}
unwrapEq :: Wrapper a b -> a :~: b
unwrapEq (Wrapper p) = p

{-# NOINLINE fromMaybeW #-}
fromMaybeW :: Maybe a -> a
fromMaybeW (Just x) = x
fromMaybeW Nothing  = error "unpacked-wrapper"

{-# NOINLINE exploitWrapper #-}
exploitWrapper :: Maybe (Wrapper Int Bool) -> Int -> Bool
exploitWrapper mw x = case unwrapEq (fromMaybeW mw) of Refl -> x

-- Unary equality class newtype wrapper: MUST NOT be erased.
data EqDict a b where
  EqDict :: (a ~ b) => EqDict a b

data Box a b = Box !(EqDict a b)

{-# NOINLINE unboxEq #-}
{-# TOTAL unboxEq #-}
unboxEq :: Box a b -> a :~: b
unboxEq (Box EqDict) = Refl

{-# NOINLINE exploitBox #-}
exploitBox :: Maybe (Box Int Bool) -> Int -> Bool
exploitBox mb x = case unboxEq (fromMaybeW mb) of Refl -> x

-- Unit-returning strictness helper: MUST NOT be erased.
{-# NOINLINE rnfList #-}
{-# TOTAL rnfList #-}
rnfList :: List Int -> ()
rnfList Nil          = ()
rnfList (Cons !x xs) = x `seq` rnfList xs

{-# NOINLINE mkBadList #-}
mkBadList :: Bool -> List Int
mkBadList True  = Nil
mkBadList False = Cons (error "rnf-unit") Nil

vecHead :: Vec a (Succ n) -> a
vecHead (VCons x _) = x

expectFail :: String -> a -> IO ()
expectFail label x = do
  r <- (evaluate x >> pure "BAD") `catch` \(_ :: SomeException) -> pure ("preserved:" ++ label)
  putStrLn r

main :: IO ()
main = do
  -- Infinite Nat would diverge if plusZeroR were called at runtime.
  let infNat :: Nat
      infNat = Succ infNat
  print (testCaseErased infNat)
  putStrLn (testValueErased infNat)
  print (vecHead (useProof (Succ (Succ Zero)) (VCons 7 (VCons 9 VNil))))
  expectFail "partial"     (usePartial Zero)
  expectFail "terminating" (useTerm Zero)
  expectFail "unproven"    (useUnproven Zero)
  expectFail "sym"         (exploitSym (error "sym") 42)
  expectFail "tricky"      (exploitTricky (error "tricky") True)
  expectFail "listvoid"    (exploitListVoid (Cons (error "listvoid") Nil) True)
  expectFail "absurd"      (exploitAbsurd (error "absurd") 42)
  expectFail "wrapper"     (exploitWrapper Nothing 42)
  expectFail "box"         (exploitBox Nothing 42)
  expectFail "rnf"         (rnfList (mkBadList False))

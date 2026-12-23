{-# LANGUAGE DependentTypes, DataKinds, TemplateHaskell #-}
-- Helper definitions for typed-quotation plumbing tests:
-- foreach signatures, dependent case refinement, and type let product patterns.
module ThTypedQuotePlumbingLib where

import Data.Proxy (Proxy(..))
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (Lift(..))

data Nat = Z | S Nat
  deriving (Eq, Show)

data Vec a (n :: Nat) where
  VNil  :: Vec a Z
  VCons :: a -> Vec a n -> Vec a (S n)

data Pair2 a b = MkPair2 a b

-- Tag indexed by Nat with constructor-specific Lift instances so lifting a
-- branch-refined Tag proves the typed/untyped quote saw the refined type.
data Tag (n :: Nat) where
  TZ :: Tag Z
  TS :: Tag (S k)

instance Lift (Tag Z) where
  liftTyped TZ = [|| TZ ||]

instance Lift (Tag (S k)) where
  liftTyped TS = [|| TS ||]

vlen :: forall a n. Vec a n -> Int
vlen VNil = 0
vlen (VCons _ xs) = 1 + vlen xs

-- 1. Typed quotation containing a foreach signature, constructor equations,
--    and a nested local signature referencing the ambient retained index.
foreachTypedQuote :: Code Q (Nat -> Int)
foreachTypedQuote =
  [|| \n ->
        let rep :: foreach (k :: Nat) -> Vec Int k
            rep Z     = VNil
            rep (S m) =
              let rest :: Vec Int m
                  rest = rep m
              in VCons 1 rest
        in vlen (rep n) ||]

-- 2. Typed quotation containing a dependent case on a retained binder.
depCaseInTypedQuote :: Code Q (Nat -> Int)
depCaseInTypedQuote =
  [|| \n ->
        let rep :: foreach (k :: Nat) -> Vec Int k
            rep k = case k of
              Z   -> VNil
              S m -> VCons 2 (rep m)
        in vlen (rep n) ||]

-- 3. Dependent case whose branches contain name quotes, typed quotes
--    capturing branch-refined values, and untyped quotes lifting refined values.
depCaseWithNameQuote :: foreach (n :: Nat) -> Vec Int n
depCaseWithNameQuote n = case n of
  Z   -> let q = ''Int in q `seq` VNil
  S k -> let q = ''Bool in q `seq` VCons 3 (depCaseWithNameQuote k)

depCaseWithTypedQuote :: foreach (n :: Nat) -> Tag n -> Code Q Int
depCaseWithTypedQuote n t = case n of
  Z   -> [|| case t of TZ -> 10 ||]
  S _ -> [|| case t of TS -> 20 ||]

depCaseWithUntypedQuote :: foreach (n :: Nat) -> Tag n -> Q Exp
depCaseWithUntypedQuote n t = case n of
  Z   -> [| case t of TZ -> (30 :: Int) |]
  S _ -> [| case t of TS -> (40 :: Int) |]

-- 4. Constructor patterns in type lets inside untyped and typed quotations.
quotedProdType :: Q Type
quotedProdType = [t| let (MkPair2 a b) = 'MkPair2 Int Bool in (a, b) |]

quotedProdWild :: Q Type
quotedProdWild = [t| let (MkPair2 _ _) = 'MkPair2 Int Bool in Int |]

quotedProdTypedCode :: Code Q (Proxy Int)
quotedProdTypedCode = [|| Proxy :: Proxy (let (MkPair2 a _) = 'MkPair2 Int Bool in a) ||]

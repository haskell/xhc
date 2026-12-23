{-# LANGUAGE AllowAmbiguousTypes, ClassMethodHeaders, DataKinds, DependentTypes, FlexibleContexts, GADTs, LinearTypes, ScopedTypeVariables, TypeApplications #-}
-- | Provider definitions for Template Haskell reification of retained types
-- with scoped dictionaries, class method applications, term applications,
-- opaque constants/callbacks, and source/uninterpreted families.
module ThReifyRetainedAppsLib where

import Data.Proxy (Proxy(..))
import GHC.Matchability (U)

data Nat = Z | S Nat
  deriving (Eq, Show)

data Vec a (n :: Nat) where
  VNil  :: Vec a Z
  VCons :: a -> Vec a n -> Vec a (S n)

data Tag (b :: Bool) = Tag Int
  deriving (Eq, Show)

data AnyTag (a :: k) = AnyTag Int
  deriving (Eq, Show)

data Stored (f :: Bool %U -> Bool) = Stored
  deriving (Eq, Show)

class Choose a where
  choose :: a -> Bool

instance Choose Bool where
  choose b = b

class Choose a => SuperChoose a

instance SuperChoose Bool

class Convert a b where
  convert :: a -> b

instance Convert Bool Int where
  convert True  = 1
  convert False = 0

instance Convert Bool Bool where
  convert b = not b

class First a b where
  first b @a :: a -> Bool

instance First Bool Int where
  first Int b = b

-- | Certified source family T:add.
add :: Nat -> Nat -> Nat
add Z     m = m
add (S n) m = S (add n m)

-- | Partial function producing an uninterpreted family U:partialNat.
partialNat :: Nat -> Nat
partialNat (S n) = n
partialNat Z     = error "partialNat Z"

-- | External opaque constant (TermVarTy).
data Op = MkOp Bool
  deriving (Eq, Show)

opConst :: Op
opConst = MkOp True
{-# NOINLINE opConst #-}

-- | External opaque function (TermVarTy / TermAppTy).
opFn :: Bool -> Bool
opFn b = not b
{-# NOINLINE opFn #-}

-- 1. Unary scoped class method application (DepDictTy + ClassAppTy).
chooseTagged :: forall a. Choose a => foreach (x :: a) -> Tag (choose x)
chooseTagged x = Tag (if choose x then 1 else 0)

-- 2. Mixed ordinary constraint + scoped dictionary, curried binary operator.
eqTagged :: forall a. (Show a, Eq a) => foreach (x :: a) -> foreach (y :: a) -> (Tag ((==) x y), String)
eqTagged x y = (Tag (if x == y then 2 else 3), show x)

-- 3. Superclass dictionary projection in ClassAppTy.
superChooseTagged :: forall a. SuperChoose a => foreach (x :: a) -> Tag (choose x)
superChooseTagged x = Tag (if choose x then 4 else 5)

-- 4. Ambiguous multi-dictionary class method requiring explicit @a @Bool.
ambigConvertTagged :: forall a. (Convert a Int, Convert a Bool) => foreach (x :: a) -> Tag (convert @a @Bool x)
ambigConvertTagged x = Tag (if convert @a @Bool x then 6 else 7)

-- 5. Class method with -XClassMethodHeaders required type argument.
headerMethodTagged :: forall a b. First a b => foreach (x :: a) -> Tag (first b x)
headerMethodTagged x = Tag (if first b x then 8 else 9)

-- 6. Local retained function binder (TermAppTy and curried AppTy (TermAppTy ..)).
localCallbackApp :: foreach (f :: Bool -> Bool) -> foreach (x :: Bool) -> Tag (f x)
localCallbackApp _ _ = Tag 10

localCurriedApp :: foreach (g :: Bool -> Bool -> Bool) -> foreach (x :: Bool) -> foreach (y :: Bool) -> Tag (g x y)
localCurriedApp _ _ _ = Tag 11

-- 7. Certified source table application (T:add).
vappend :: forall a. foreach (n :: Nat) -> foreach (m :: Nat) -> Vec a n -> Vec a m -> Vec a (add n m)
vappend Z     _ VNil         ys = ys
vappend (S k) m (VCons x xs) ys = VCons x (vappend k m xs ys)

-- 8. Uninterpreted family application (U:partialNat).
uninterpApp :: foreach (n :: Nat) -> Proxy (partialNat n)
uninterpApp _ = Proxy

-- 9. Vacuous strict constructor for reifyType DataCon check.
data VacStrict where
  MkVacStrict :: foreach (n :: Nat) -> !Int -> VacStrict

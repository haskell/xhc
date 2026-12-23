{-# LANGUAGE DataKinds, DependentTypes, GADTs, LinearTypes, TemplateHaskell #-}
-- | Helper definitions for Template Haskell quotations inside and containing
-- retained constructor equations, multi-equation GADT matches, linear grouped
-- constructor equations, dependent case branches, and type-let product patterns.
module ThRetainedConQuoteLib where

import Language.Haskell.TH
import Language.Haskell.TH.Syntax (Lift(..))

data Nat = Z | S Nat
  deriving (Eq, Show, Lift)

data Vec a (n :: Nat) where
  VNil  :: Vec a Z
  VCons :: a -> Vec a n -> Vec a (S n)

data Tag (n :: Nat) where
  TZ :: Tag Z
  TS :: Tag (S k)

instance Lift (Tag Z) where
  liftTyped TZ = [|| TZ ||]

instance Lift (Tag (S k)) where
  liftTyped TS = [|| TS ||]

-- 1. Constructor equations with later retained argument + typed quotation.
laterRetTyped :: foreach (n :: Nat) -> foreach (m :: Nat) -> Tag n -> Tag m -> Code Q Int
laterRetTyped Z     m1 TZ _ = [|| case m1 of { Z -> 1; S _ -> 2 } ||]
laterRetTyped (S _) m2 TS _ = [|| case m2 of { Z -> 3; S _ -> 4 } ||]

-- 2. Constructor equations with later retained argument + untyped quotation.
laterRetUntyped :: foreach (n :: Nat) -> foreach (m :: Nat) -> Tag n -> Tag m -> Q Exp
laterRetUntyped Z     m1 TZ _ = [| case m1 of { Z -> (11 :: Int); S _ -> 12 } |]
laterRetUntyped (S _) m2 TS _ = [| case m2 of { Z -> (13 :: Int); S _ -> 14 } |]

-- 3. Multi-equation GADT match over a variable foreach column + typed/untyped quotes.
varGrpTyped :: foreach (n :: Nat) -> Tag n -> Code Q Int
varGrpTyped n TZ = [|| case n of { Z -> 21; S _ -> 0 } ||]
varGrpTyped m TS = [|| case m of { Z -> 0; S _ -> 22 } ||]

varGrpUntyped :: foreach (n :: Nat) -> Tag n -> Q Exp
varGrpUntyped n TZ = [| case n of { Z -> (31 :: Int); S _ -> 0 } |]
varGrpUntyped m TS = [| case m of { Z -> 0; S _ -> (32 :: Int) } |]

-- 4. Linear grouped constructor equations (1 and 2 linear args) + typed/untyped quotes.
linGrp1Typed :: foreach (n :: Nat) -> Bool %1 -> Code Q Int
linGrp1Typed Z      True  = [|| 41 ||]
linGrp1Typed Z      False = [|| 42 ||]
linGrp1Typed (S k1) True  = [|| case k1 of { Z -> 43; S _ -> 44 } ||]
linGrp1Typed (S k2) False = [|| case k2 of { Z -> 45; S _ -> 46 } ||]

linGrp2Typed :: foreach (n :: Nat) -> Tag n %1 -> Bool %1 -> Code Q Int
linGrp2Typed Z      TZ True  = [|| 51 ||]
linGrp2Typed Z      TZ False = [|| 52 ||]
linGrp2Typed (S k1) TS True  = [|| case k1 of { Z -> 53; S _ -> 54 } ||]
linGrp2Typed (S k2) TS False = [|| case k2 of { Z -> 55; S _ -> 56 } ||]

linGrp2Untyped :: foreach (n :: Nat) -> Tag n %1 -> Bool %1 -> Q Exp
linGrp2Untyped Z      TZ True  = [| (61 :: Int) |]
linGrp2Untyped Z      TZ False = [| (62 :: Int) |]
linGrp2Untyped (S k1) TS True  = [| case k1 of { Z -> (63 :: Int); S _ -> 64 } |]
linGrp2Untyped (S k2) TS False = [| case k2 of { Z -> (65 :: Int); S _ -> 66 } |]

-- 5. Constructor equations with later retained arguments inside a typed quotation.
conEqInTypedQuote :: Code Q (Nat -> Nat -> Int)
conEqInTypedQuote =
  [|| \n m ->
        let addLen :: foreach (x :: Nat) -> foreach (y :: Nat) -> Vec Int x -> Vec Int y -> Int
            addLen Z     y VNil         _  = case y of { Z -> 0; S _ -> 10 }
            addLen (S k) y (VCons _ xs) ys = 1 + addLen k y xs ys
            rep :: foreach (k :: Nat) -> Vec Int k
            rep Z     = VNil
            rep (S k) = VCons 1 (rep k)
        in addLen n m (rep n) (rep m) ||]

-- 6. Untyped declaration quotation with foreach, dependent case, constructor equations,
--    and nested constructor patterns in type let.
untypedDeclQuote :: Q [Dec]
untypedDeclQuote =
  [d| data Box a = MkBox a
      data Pair2 a b = MkPair2 a b
      type UnwrapFirst p = let { (MkPair2 b _) = p; (MkBox a) = b } in a
      depAdd :: foreach (x :: Nat) -> foreach (y :: Nat) -> Vec Int x -> Vec Int y -> Int
      depAdd Z     y VNil         _  = case y of { Z -> 0; S _ -> 100 }
      depAdd (S k) y (VCons _ xs) ys = 1 + depAdd k y xs ys
  |]

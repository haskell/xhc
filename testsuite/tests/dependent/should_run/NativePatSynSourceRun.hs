{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}

module Main where

import Data.Type.Equality ((:~:)(..))
import NativePatSynSourceLib

pattern LZero :: Nat
pattern LZero = Z

pattern LSucc :: Nat -> Nat
pattern LSucc n = S n

pattern LOne :: Nat
pattern LOne <- S Z

pattern LWeird :: Nat
pattern LWeird <- Z where
  LWeird = S Z

lIsZero :: Nat -> Bool
lIsZero Z     = True
lIsZero (S _) = False

pattern LIsZero :: Nat
pattern LIsZero <- (lIsZero -> True)

fLhs :: Nat -> Nat
fLhs LZero     = Z
fLhs (LSucc n) = S (fLhs n)

fRhs :: Nat -> Nat
fRhs Z     = LZero
fRhs (S n) = LSucc (fRhs n)

fUni :: Nat -> Nat
fUni LOne = Z
fUni n    = S n

fWeird :: Nat -> Nat
fWeird LWeird = LWeird
fWeird (S n)  = n

fView :: Nat -> Nat
fView LIsZero = Z
fView n       = S n

evenP :: Nat -> Bool
evenP LZero     = True
evenP (LSucc n) = oddP n

oddP :: Nat -> Bool
oddP LZero     = False
oddP (LSucc n) = evenP n

gLhs :: Nat -> Nat
gLhs Zero     = Z
gLhs (Succ n) = S (gLhs n)

gRhs :: Nat -> Nat
gRhs Z     = Zero
gRhs (S n) = Succ (gRhs n)

gUni :: Nat -> Nat
gUni One = Z
gUni n   = S n

gWeird :: Nat -> Nat
gWeird Weird = Weird
gWeird (S n) = n

gView :: Nat -> Nat
gView IsZero = Z
gView n      = S n

gEvenView :: Nat -> Nat
gEvenView IsEven = Z
gEvenView n      = S n

gTwo :: Nat -> Nat
gTwo Two = Z
gTwo n   = S n

gPoly :: Maybe a -> Maybe a
gPoly (MyJust x) = MyJust x
gPoly Nothing    = Nothing

gBang :: Nat -> Nat
gBang x = BangSucc x

gNatBang :: Nat -> Nat
gNatBang (NatBang _) = Z
gNatBang Z           = S Z

gStrict :: Nat -> SNat
gStrict x = StrictS x

pFLhs :: foreach (n :: Nat) -> fLhs (S n) :~: S (fLhs n)
pFLhs _ = Refl

pFRhs :: foreach (n :: Nat) -> fRhs (S n) :~: S (fRhs n)
pFRhs _ = Refl

pFUni0 :: fUni Z :~: S Z
pFUni0 = Refl

pFUni1 :: fUni (S Z) :~: Z
pFUni1 = Refl

pFUni2 :: foreach (k :: Nat) -> fUni (S (S k)) :~: S (S (S k))
pFUni2 _ = Refl

pFWeird0 :: fWeird Z :~: S Z
pFWeird0 = Refl

pFWeirdS :: foreach (n :: Nat) -> fWeird (S n) :~: n
pFWeirdS _ = Refl

pFView0 :: fView Z :~: Z
pFView0 = Refl

pFViewS :: foreach (n :: Nat) -> fView (S n) :~: S (S n)
pFViewS _ = Refl

pEven2 :: evenP (S (S Z)) :~: True
pEven2 = Refl

pEvenS :: foreach (n :: Nat) -> evenP (S (S n)) :~: evenP n
pEvenS _ = Refl

pGLhs :: foreach (n :: Nat) -> gLhs (S n) :~: S (gLhs n)
pGLhs _ = Refl

pGRhs :: foreach (n :: Nat) -> gRhs (S n) :~: S (gRhs n)
pGRhs _ = Refl

pGUni0 :: gUni Z :~: S Z
pGUni0 = Refl

pGUni1 :: gUni (S Z) :~: Z
pGUni1 = Refl

pGUni2 :: foreach (k :: Nat) -> gUni (S (S k)) :~: S (S (S k))
pGUni2 _ = Refl

pGWeird0 :: gWeird Z :~: S Z
pGWeird0 = Refl

pGView0 :: gView Z :~: Z
pGView0 = Refl

pGViewS :: foreach (n :: Nat) -> gView (S n) :~: S (S n)
pGViewS _ = Refl

pGEven0 :: gEvenView Z :~: Z
pGEven0 = Refl

pGEven1 :: gEvenView (S Z) :~: S (S Z)
pGEven1 = Refl

pGEven2 :: gEvenView (S (S Z)) :~: Z
pGEven2 = Refl

pGTwo2 :: gTwo (S (S Z)) :~: Z
pGTwo2 = Refl

pGPoly :: forall a (x :: a). gPoly (Just x) :~: Just x
pGPoly = Refl

pGPriv :: foreach (n :: Nat) -> fPriv (S n) :~: S (fPriv n)
pGPriv _ = Refl

pGLib :: fLib Z :~: S Z
pGLib = Refl

pGBang :: gBang Z :~: S Z
pGBang = Refl

pGNatBang :: gNatBang (S Z) :~: Z
pGNatBang = Refl

pGStrict :: gStrict Z :~: SS Z
pGStrict = Refl

main :: IO ()
main = do
  print (fLhs (S Z), fRhs (S Z), fUni (S Z), fWeird Z, fView Z, evenP (S (S Z)))
  print (gLhs (S Z), gRhs (S Z), gUni (S Z), gWeird Z, gView Z, gEvenView (S (S Z)), gTwo (S (S Z)), gPoly (Just Z))
  print (fPriv Z, fLib Z, gBang Z, gNatBang (S Z), gStrict Z)

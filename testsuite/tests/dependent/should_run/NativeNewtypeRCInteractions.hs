{-# LANGUAGE BangPatterns, DataKinds, DependentTypes, GADTs, LinearTypes, PolyKinds, ScopedTypeVariables, TypeFamilies, TypeOperators #-}
module Main where

import Control.Exception (ErrorCall, evaluate, try)
import Data.Kind (Type)

data Nat = Z | S Nat

natToInt :: Nat -> Int
natToInt Z = 0
natToInt (S n) = 1 + natToInt n

newtype Wrap = MkWrap Nat
newtype WrapT a = MkWrapT a

type family Id (a :: Type) :: Type where
  Id a = a

data Proxy' (x :: k) = MkProxy'

-- 1. L11 x L12: nominal domain equality on DepFunTy with parameterized newtypes.
convNt :: (foreach (w :: WrapT (Id Nat)) -> Proxy' w -> Int)
       -> (foreach (w :: WrapT Nat) -> Proxy' w -> Int)
convNt h = h

convNtRev :: (foreach (w :: WrapT Nat) -> Proxy' w -> Int)
          -> (foreach (w :: WrapT (Id Nat)) -> Proxy' w -> Int)
convNtRev h = h

vacNt :: (foreach (w :: WrapT (Id Nat)) -> Int)
      -> (WrapT Nat -> Int)
vacNt h = h

givenNt :: forall a. (a ~ Nat)
        => (foreach (w :: WrapT (Id a)) -> Proxy' w -> Int)
        -> (foreach (w :: WrapT Nat) -> Proxy' w -> Int)
givenNt h = h

useWrapFam :: foreach (w :: WrapT (Id Nat)) -> Proxy' w -> Int
useWrapFam !(MkWrapT n) MkProxy' = natToInt n

useWrapNat :: foreach (w :: WrapT Nat) -> Proxy' w -> Int
useWrapNat (MkWrapT Z)     MkProxy' = 0
useWrapNat (MkWrapT (S k)) MkProxy' = 1 + natToInt k

useWrapVac :: foreach (w :: WrapT (Id Nat)) -> Int
useWrapVac (MkWrapT _) = 42

useWrapGiven :: forall a. (a ~ Nat) => foreach (w :: WrapT (Id a)) -> Proxy' w -> Int
useWrapGiven !(MkWrapT n) MkProxy' = 100 + natToInt n

-- 2. L11 x shared nested field proofs: nested newtype patterns inside a
-- retained-field constructor before a later GADT match.
data Exists (p :: b -> Type) where
  MkExists :: forall (b :: Type) (p :: b -> Type).
              foreach (y :: b) -> p y -> Exists p

data NtFactor (p :: Wrap -> Type) (r :: Nat -> Type) (e :: Exists p) where
  MkNtFactor :: forall (p :: Wrap -> Type) (r :: Nat -> Type)
                       (k :: Nat) (w :: p (MkWrap (S k))).
                r k -> NtFactor p r (MkExists (MkWrap (S k)) w)

data NtBangFactor (p :: Wrap -> Type) (r :: Nat -> Type) (e :: Exists p) where
  MkNtBangFactor :: forall (p :: Wrap -> Type) (r :: Nat -> Type)
                           (n :: Nat) (w :: p (MkWrap n)).
                    r n -> NtBangFactor p r (MkExists (MkWrap n) w)

data NtRes (p :: Wrap -> Type) (e1 :: Exists p) (e2 :: Exists p) where
  MkNtRes :: forall (p :: Wrap -> Type)
                    (x1 :: Wrap) (w1 :: p x1)
                    (x2 :: Wrap) (w2 :: p x2).
             Int -> NtRes p (MkExists x1 w1) (MkExists x2 w2)

data NtBangRes (p :: Wrap -> Type) (e1 :: Exists p) (e2 :: Exists p) where
  MkNtBangRes :: forall (p :: Wrap -> Type)
                        (n1 :: Nat) (w1 :: p (MkWrap n1))
                        (n2 :: Nat) (w2 :: p (MkWrap n2)).
                 Int -> NtBangRes p (MkExists (MkWrap n1) w1) (MkExists (MkWrap n2) w2)

data WTag (w :: Wrap) where
  MkWTag :: Int -> WTag w

data NWit (n :: Nat) where
  MkNWit :: Int -> NWit n

readNtRes :: NtRes p e1 e2 -> Int
readNtRes (MkNtRes k) = k

readNtBangRes :: NtBangRes p e1 e2 -> Int
readNtBangRes (MkNtBangRes k) = k

lamNestedNtCon :: forall (p :: Wrap -> Type) (r :: Nat -> Type).
                  (forall (k :: Nat). r k -> Int) ->
                  foreach (e1 :: Exists p) (e2 :: Exists p) ->
                  NtFactor p r e2 ->
                  NtRes p e1 e2
lamNestedNtCon f =
  \(MkExists (MkWrap (S _)) _) (MkExists (MkWrap (S _)) _) (MkNtFactor rx) ->
    MkNtRes (f rx)

eqNestedNtCon :: (forall (k :: Nat). NWit k -> Int) ->
                 foreach (e1 :: Exists WTag) (e2 :: Exists WTag) ->
                 NtFactor WTag NWit e2 ->
                 NtRes WTag e1 e2
eqNestedNtCon f (MkExists (MkWrap (S _)) w1)
                (MkExists (MkWrap (S _)) w2)
                (MkNtFactor rx) =
  case (w1, w2) of
    (MkWTag t1, MkWTag t2) -> MkNtRes (f rx + t1 + t2)

lamNestedNtBang :: forall (p :: Wrap -> Type) (r :: Nat -> Type).
                   (forall (n :: Nat). r n -> Int) ->
                   foreach (e1 :: Exists p) (e2 :: Exists p) ->
                   NtBangFactor p r e2 ->
                   NtBangRes p e1 e2
lamNestedNtBang f =
  \(MkExists !(MkWrap _) _) (MkExists !(MkWrap _) _) (MkNtBangFactor rx) ->
    MkNtBangRes (f rx)

-- 3. L11 x L13: multi-row newtype and nested newtype patterns before %1.
data Pair a b = MkPair a b

data WTok (w :: Wrap) where
  WTokZ :: Int -> WTok (MkWrap Z)
  WTokS :: Int -> WTok (MkWrap (S n))

data PWTok (p :: Pair Wrap Bool) where
  PWZT :: Int -> PWTok (MkPair (MkWrap Z) True)
  PWZF :: Int -> PWTok (MkPair (MkWrap Z) False)
  PWST :: Int -> PWTok (MkPair (MkWrap (S n)) True)
  PWSF :: Int -> PWTok (MkPair (MkWrap (S n)) False)

pickWrapLin :: foreach (w :: Wrap) -> WTok w %1 -> Bool %1 -> Int
pickWrapLin (MkWrap Z)     (WTokZ k) True  = k + 1
pickWrapLin (MkWrap Z)     (WTokZ k) False = k + 2
pickWrapLin (MkWrap (S _)) (WTokS k) True  = k + 10
pickWrapLin (MkWrap (S _)) (WTokS k) False = k + 20

pickPairWrapLin :: foreach (p :: Pair Wrap Bool) -> PWTok p %1 -> Int
pickPairWrapLin (MkPair (MkWrap Z)     True)  (PWZT k) = k + 1
pickPairWrapLin (MkPair (MkWrap Z)     False) (PWZF k) = k + 2
pickPairWrapLin (MkPair (MkWrap (S _)) True)  (PWST k) = k + 3
pickPairWrapLin (MkPair (MkWrap (S _)) False) (PWSF k) = k + 4

pickPairWrapGrouped :: foreach (p :: Pair Wrap Bool) -> PWTok p %1 -> Bool %1 -> Int
pickPairWrapGrouped (MkPair (MkWrap Z)     True)  (PWZT k) True  = k + 10
pickPairWrapGrouped (MkPair (MkWrap Z)     True)  (PWZT k) False = k + 11
pickPairWrapGrouped (MkPair (MkWrap Z)     False) (PWZF k) True  = k + 20
pickPairWrapGrouped (MkPair (MkWrap Z)     False) (PWZF k) False = k + 21
pickPairWrapGrouped (MkPair (MkWrap (S _)) True)  (PWST k) True  = k + 30
pickPairWrapGrouped (MkPair (MkWrap (S _)) True)  (PWST k) False = k + 31
pickPairWrapGrouped (MkPair (MkWrap (S _)) False) (PWSF k) True  = k + 40
pickPairWrapGrouped (MkPair (MkWrap (S _)) False) (PWSF k) False = k + 41

runNested :: foreach (k1 :: Nat) (k2 :: Nat) (wBad :: Wrap) ->
             WTag (MkWrap (S k1)) -> WTag (MkWrap (S k2)) -> WTag wBad -> IO ()
runNested k1 k2 wBad t1 t2 tBad = do
  let unWit :: forall (n :: Nat). NWit n -> Int
      unWit (MkNWit m) = m
  -- Unused inner fields k1 and k2 stay lazy under MkWrap (S _).
  print (readNtRes (lamNestedNtCon @WTag @NWit unWit
                      (MkExists (MkWrap (S k1)) t1)
                      (MkExists (MkWrap (S k2)) t2)
                      (MkNtFactor (MkNWit 7))))
  print (readNtRes (eqNestedNtCon unWit
                      (MkExists (MkWrap (S k1)) t1)
                      (MkExists (MkWrap (S k2)) t2)
                      (MkNtFactor (MkNWit 7))))
  print (readNtBangRes (lamNestedNtBang @WTag @NWit unWit
                          (MkExists (MkWrap (S k1)) t1)
                          (MkExists (MkWrap (S k2)) t2)
                          (MkNtBangFactor (MkNWit 9))))
  -- Matching MkWrap (S _) or !(MkWrap _) forces a bottom newtype field.
  r1 <- try (evaluate (readNtRes (lamNestedNtCon @WTag @NWit unWit
                                    (MkExists wBad tBad)
                                    (MkExists (MkWrap (S k2)) t2)
                                    (MkNtFactor (MkNWit 7))))) :: IO (Either ErrorCall Int)
  r2 <- try (evaluate (readNtBangRes (lamNestedNtBang @WTag @NWit unWit
                                        (MkExists wBad tBad)
                                        (MkExists (MkWrap (S k2)) t2)
                                        (MkNtBangFactor (MkNWit 9))))) :: IO (Either ErrorCall Int)
  print (either (const True) (const False) r1, either (const True) (const False) r2)

main :: IO ()
main = do
  let w0 = MkWrapT Z :: WrapT Nat
      w2 = MkWrapT (S (S Z)) :: WrapT Nat
      wLazy = MkWrapT (error "vacuous newtype should stay lazy") :: WrapT Nat
  print (convNt useWrapFam w0 MkProxy', convNt useWrapFam w2 MkProxy')
  print (convNt (convNtRev useWrapNat) w0 MkProxy', convNt (convNtRev useWrapNat) w2 MkProxy')
  print (vacNt useWrapVac wLazy)
  print (givenNt @Nat useWrapGiven w2 MkProxy')
  let k1 = error "unused k1" :: Nat
      k2 = error "unused k2" :: Nat
      wBad = error "nested wrap forced" :: Wrap
  runNested k1 k2 wBad (MkWTag 1) (MkWTag 2) (MkWTag 3)
  print (pickWrapLin (MkWrap Z) (WTokZ 5) True,
         pickWrapLin (MkWrap Z) (WTokZ 5) False,
         pickWrapLin (MkWrap (S Z)) (WTokS 5) True,
         pickWrapLin (MkWrap (S Z)) (WTokS 5) False)
  print (pickPairWrapLin (MkPair (MkWrap Z) True) (PWZT 5),
         pickPairWrapLin (MkPair (MkWrap Z) False) (PWZF 5),
         pickPairWrapLin (MkPair (MkWrap (S Z)) True) (PWST 5),
         pickPairWrapLin (MkPair (MkWrap (S Z)) False) (PWSF 5))
  print (pickPairWrapGrouped (MkPair (MkWrap Z) True) (PWZT 5) False,
         pickPairWrapGrouped (MkPair (MkWrap Z) False) (PWZF 5) True,
         pickPairWrapGrouped (MkPair (MkWrap (S Z)) True) (PWST 5) False,
         pickPairWrapGrouped (MkPair (MkWrap (S Z)) False) (PWSF 5) True)

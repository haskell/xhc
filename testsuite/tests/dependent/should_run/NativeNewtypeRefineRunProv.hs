{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
module NativeNewtypeRefineRunProv where

import Data.Proxy (Proxy (..))

data Nat = Zero | Succ Nat deriving (Eq, Show)

plus :: Nat -> Nat -> Nat
plus Zero m = m
plus (Succ n) m = Succ (plus n m)

toInt :: Nat -> Int
toInt Zero = 0
toInt (Succ n) = 1 + toInt n

isZero :: Nat -> Bool
isZero Zero = True
isZero (Succ _) = False

newtype Wrap = MkWrap Nat
newtype W1 = MkW1 Nat
newtype W2 = MkW2 W1
newtype RecWrap = MkRecWrap { unRecWrap :: Nat }
newtype WrapInt = MkWI Int

data Box where
  MkBox :: foreach (w :: Wrap) -> Proxy w -> Box

useZero :: Proxy ('MkWrap 'Zero) -> Int
useZero Proxy = 10

useSucc :: foreach (k :: Nat) -> Proxy ('MkWrap ('Succ k)) -> Int
useSucc k Proxy = 20 + toInt k

useWrap :: foreach (n :: Nat) -> Proxy ('MkWrap n) -> Int
useWrap n Proxy = 30 + toInt n

useW2Zero :: Proxy ('MkW2 ('MkW1 'Zero)) -> Int
useW2Zero Proxy = 100

useW2Succ :: foreach (k :: Nat) -> Proxy ('MkW2 ('MkW1 ('Succ k))) -> Int
useW2Succ k Proxy = 200 + toInt k

useW2 :: foreach (n :: Nat) -> Proxy ('MkW2 ('MkW1 n)) -> Int
useW2 n Proxy = 300 + toInt n

useW2Mid :: foreach (w1 :: W1) -> Proxy ('MkW2 w1) -> Int
useW2Mid (MkW1 n) Proxy = 400 + toInt n

useWI :: foreach (n :: Int) -> Proxy ('MkWI n) -> Int
useWI n Proxy = 500 + n

useRec :: foreach (n :: Nat) -> Proxy ('MkRecWrap n) -> Int
useRec n Proxy = 600 + toInt n

{-# INLINE innerMatch #-}
innerMatch :: foreach (w :: Wrap) -> Proxy w -> Int
innerMatch (MkWrap Zero) p = useZero p
innerMatch (MkWrap (Succ k)) p = useSucc k p

{-# INLINE nestedNewtypeMatch #-}
nestedNewtypeMatch :: foreach (w :: W2) -> Proxy w -> Int
nestedNewtypeMatch (MkW2 (MkW1 Zero)) p = useW2Zero p
nestedNewtypeMatch (MkW2 (MkW1 (Succ k))) p = useW2Succ k p

deepMatch :: foreach (w :: Wrap) -> Proxy w -> Int
deepMatch (MkWrap Zero) p = useZero p
deepMatch (MkWrap (Succ Zero)) (Proxy :: Proxy ('MkWrap ('Succ 'Zero))) = 25
deepMatch (MkWrap (Succ (Succ k))) (Proxy :: Proxy ('MkWrap ('Succ ('Succ k)))) = 26 + toInt k

{-# INLINE bangOuter #-}
bangOuter :: foreach (w :: Wrap) -> Proxy w -> Int
bangOuter !(MkWrap n) p = useWrap n p

{-# INLINE bangInner #-}
bangInner :: foreach (w :: Wrap) -> Proxy w -> Int
bangInner (MkWrap !n) p = useWrap n p

{-# INLINE bangNested #-}
bangNested :: foreach (w :: W2) -> Proxy w -> Int
bangNested (MkW2 !(MkW1 n)) p = useW2 n p

{-# INLINE bangMid #-}
bangMid :: foreach (w :: W2) -> Proxy w -> Int
bangMid (MkW2 !w1) p = useW2Mid w1 p

{-# INLINE bangOpaque #-}
bangOpaque :: foreach (w :: WrapInt) -> Proxy w -> Int
bangOpaque !(MkWI n) p = useWI n p

{-# INLINE bangRec #-}
bangRec :: foreach (w :: RecWrap) -> Proxy w -> Int
bangRec !(MkRecWrap { unRecWrap = n }) p = useRec n p

mixedMatch :: foreach (w :: Wrap) -> Proxy w -> Int
mixedMatch (MkWrap Zero) p = useZero p
mixedMatch !(MkWrap n) p = useWrap n p

guardedBang :: foreach (w :: Wrap) -> Proxy w -> Int
guardedBang !(MkWrap n) p | isZero n = useWrap n p + 1
guardedBang !(MkWrap n) p = useWrap n p + 2

laterCol :: Bool -> foreach (w :: Wrap) -> Proxy w -> Int
laterCol True (MkWrap Zero) p = useZero p
laterCol True (MkWrap (Succ k)) p = useSucc k p
laterCol False !(MkWrap n) p = useWrap n p

twoCol :: foreach (w1 :: Wrap) -> foreach (w2 :: Wrap) -> Proxy '(w1, w2) -> Int
twoCol (MkWrap Zero) (MkWrap Zero) (Proxy :: Proxy '( 'MkWrap 'Zero, 'MkWrap 'Zero )) = 1
twoCol (MkWrap Zero) !(MkWrap m) (Proxy :: Proxy '( 'MkWrap 'Zero, 'MkWrap m )) = 2 + toInt m
twoCol !(MkWrap n) !(MkWrap m) (Proxy :: Proxy '( 'MkWrap n, 'MkWrap m )) = 3 + toInt n * 10 + toInt m

caseInner :: foreach (w :: Wrap) -> Proxy w -> Int
caseInner w p = case w of
  MkWrap Zero -> useZero p
  MkWrap (Succ k) -> useSucc k p

caseBang :: foreach (w :: Wrap) -> Proxy w -> Int
caseBang w p = case w of
  !(MkWrap n) -> useWrap n p

caseLazy :: foreach (w :: Wrap) -> Proxy w -> Int
caseLazy w _ = case w of
  MkWrap _ -> 42

lazyIgnore :: foreach (w :: Wrap) -> Proxy w -> Int
lazyIgnore (MkWrap _) _ = 42

bangIgnore :: foreach (w :: Wrap) -> Proxy w -> Int
bangIgnore !(MkWrap _) _ = 42

bangInnerIgnore :: foreach (w :: Wrap) -> Proxy w -> Int
bangInnerIgnore (MkWrap !_) _ = 42

boxInner :: Box -> Int
boxInner (MkBox (MkWrap Zero) p) = useZero p
boxInner (MkBox (MkWrap (Succ k)) p) = useSucc k p

boxBang :: Box -> Int
boxBang (MkBox !(MkWrap n) p) = useWrap n p

wrapNat :: Nat -> Wrap
wrapNat n = MkWrap n

caseCall :: foreach (n :: Nat) -> Proxy (wrapNat n) -> Int
caseCall n p = case wrapNat n of
  MkWrap Zero -> useZero p
  MkWrap (Succ k) -> useSucc k p

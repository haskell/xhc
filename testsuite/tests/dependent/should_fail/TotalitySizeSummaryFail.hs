{-# LANGUAGE DependentTypes, EmptyCase, SizedTypes #-}

-- Negative soundness controls for internal SizeSummary inference.
-- Every TOTAL binding below must stay rejected.
module TotalitySizeSummaryFail where

type List a = [a]

data Nat = Z | S Nat

-- 1. TERMINATING helper must not publish SizeSummary.
{-# TERMINATING minusTerm #-}
minusTerm :: Nat -> Nat -> Nat
minusTerm Z     _     = Z
minusTerm m     Z     = m
minusTerm (S m) (S n) = minusTerm m n

{-# TOTAL badDivTerm #-}
badDivTerm :: Nat -> Nat -> Nat
badDivTerm Z     _ = Z
badDivTerm (S m) n = S (badDivTerm (minusTerm m n) n)

-- 2. TRUSTED helper must not publish SizeSummary.
{-# TRUSTED minusTrust #-}
minusTrust :: Nat -> Nat -> Nat
minusTrust Z     _     = Z
minusTrust m     Z     = m
minusTrust (S m) (S n) = minusTrust m n

{-# TOTAL badDivTrust #-}
badDivTrust :: Nat -> Nat -> Nat
badDivTrust Z     _ = Z
badDivTrust (S m) n = S (badDivTrust (minusTrust m n) n)

-- 3. Partial / bottoming helper must not publish SizeSummary.
{-# PARTIAL minusPart #-}
minusPart :: Nat -> Nat -> Nat
minusPart Z     _     = Z
minusPart m     Z     = m
minusPart (S m) (S n) = minusPart m n

{-# TOTAL badDivPart #-}
badDivPart :: Nat -> Nat -> Nat
badDivPart Z     _ = Z
badDivPart (S m) n = S (badDivPart (minusPart m n) n)

minusBot :: Nat -> Nat -> Nat
minusBot Z     _     = error "boom"
minusBot m     Z     = m
minusBot (S m) (S n) = minusBot m n

{-# TOTAL badDivBot #-}
badDivBot :: Nat -> Nat -> Nat
badDivBot Z     _ = Z
badDivBot (S m) n = S (badDivBot (minusBot m n) n)

-- 4. Coinductive datatype must never emit inductive size edges.
{-# COINDUCTIVE Stream #-}
data Stream a = SCons a (Stream a)

streamTail :: Stream a -> Stream a
streamTail (SCons _ t) = t

{-# TOTAL badCoindStream #-}
badCoindStream :: Stream Nat -> Nat
badCoindStream s = badCoindStream (streamTail s)

-- 5. Newtype emits SizeLe only, never SizeLt.
newtype Wrap a = Wrap a

unwrap :: Wrap a -> a
unwrap (Wrap x) = x

{-# TOTAL badNewtypeSizeLoop #-}
badNewtypeSizeLoop :: Nat -> Nat
badNewtypeSizeLoop n = badNewtypeSizeLoop (unwrap (Wrap n))

-- 6. Fresh constructor wrappers must never relate upward to their fields.
split :: List a -> (List a, List a)
split []           = ([], [])
split [x]          = ([x], [])
split (x : y : zs) =
  let (ls, rs) = split zs
  in (x : ls, y : rs)

{-# TOTAL badSplitFresh #-}
badSplitFresh :: List Nat -> Nat
badSplitFresh xs = case split (Z : xs) of
  (ls, _) -> badSplitFresh ls

-- 7. Empty-case absurd must not emit vacuous SizeSummary bounds.
data Void

absurdNat :: Void -> Nat
absurdNat v = case v of {}

{-# TOTAL badAbsurdLoop #-}
badAbsurdLoop :: Void -> Nat -> Nat
badAbsurdLoop v n = badAbsurdLoop v (absurdNat v)

-- 8. Callback-result re-feeding must stay rejected.
refeed :: (a -> a) -> List a -> List a
refeed _ []      = []
refeed f (x : _) = [f (f x)]

data Rose = RNode (List Rose)

{-# TOTAL badRefeed #-}
badRefeed :: Rose -> Rose
badRefeed (RNode ts) = case refeed badRefeed ts of
  []    -> RNode []
  r : _ -> r

-- 9. Sneaky local letrec that grows a parameter before passing to callback.
sneakyLocal :: (Nat -> Nat) -> Nat -> Nat
sneakyLocal f n = go n (S n)
  where
    go Z     m = f m
    go (S k) m = go k (S m)

{-# TOTAL badSneakyLocal #-}
badSneakyLocal :: Nat -> Nat
badSneakyLocal n = sneakyLocal badSneakyLocal n

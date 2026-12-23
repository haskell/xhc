{-# LANGUAGE DependentTypes #-}
-- Client module exercising retained-result constructors with explicit outer
-- foralls and late existential foralls (both constructed and pattern-matched
-- across module boundaries).
module RetainedResultExplicitForall where

import Data.Type.Equality ((:~:) (..))
import RetainedResultExplicitForallLib

mkSpec :: W2s Int ('S 'Z)
mkSpec = MkW2s @Int (S Z) (MkBox 42)

unSpec :: W2s a n -> (Nat, a)
unSpec (MkW2s s (MkBox x)) = (s, x)

mkInf :: W2i Bool 'Z
mkInf = MkW2i Z (MkBox True)

mkRev :: WRev Int Bool ('S 'Z)
mkRev = MkWRev @Bool @Int (S Z) (MkBox 1) (MkBox False)

unRev :: WRev a b n -> (Nat, a, b)
unRev (MkWRev s (MkBox a) (MkBox b)) = (s, a, b)

mkN2 :: N Ix ('S ('S 'Z))
mkN2 = N2 (S (S Z)) (MkIx @('S 'Z)) (MkIx @('S 'Z))

unN2 :: N Ix n -> Nat
unN2 (N2 s _ _) = s

mkM2 :: M Ix ('S 'Z)
mkM2 = M2 (S Z) (MkIx @'Z) (MkIx @('S 'Z))

unM2 :: M Ix n -> Nat
unM2 (M2 s _ _) = s

specEq :: W2s Int n -> Nat
specEq (MkW2s s _) = s

n2Proof :: N Ix ('S ('S 'Z)) -> ('S ('S 'Z) :~: 'S ('S 'Z))
n2Proof (N2 _ _ _) = Refl

mkEx :: ExCon Int ('S 'Z)
mkEx = MkEx @Int @Bool (S Z) (MkBox True)

unEx :: ExCon a n -> Nat
unEx (MkEx s _) = s

mkCtx :: CtxCon Int ('S 'Z)
mkCtx = MkCtx @Int (S Z) (MkBox 7)

unCtx :: CtxCon a n -> Bool
unCtx (MkCtx _ (MkBox x)) = x == x

mkFix :: FixCon Int ('S 'Z)
mkFix = MkFix @Bool (S Z) (MkBox False)

unFix :: FixCon a n -> Nat
unFix (MkFix s _) = s

mkAtZ :: AtZ ('S 'Z) 'FZ
mkAtZ = AtZ Z (type 'FZ)

unAtZ :: AtZ n i -> Nat
unAtZ (AtZ m _) = m

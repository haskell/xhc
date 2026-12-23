{-# LANGUAGE DataKinds, DependentTypes, SizedTypes, ScopedTypeVariables, TypeApplications, GADTs, TypeOperators, AllowAmbiguousTypes #-}
module SizedBisim where

import Data.Type.Equality ((:~:)(..))
import GHC.Size

{-# COINDUCTIVE Stream #-}
data Stream (i :: Size) a = SCons
  { shead :: a
  , stail :: Delayed i (\j -> Stream j a)
  }

type StreamInf a = CoInf (\k -> Stream k a)

{-# TOTAL tailS #-}
tailS :: forall (i :: Size) (j :: Size) a. (j <# i) => Stream i a -> Stream j a
tailS s = force @i @j (stail s)

{-# TOTAL headInf #-}
headInf :: forall a. StreamInf a -> a
headInf (CoInf s) = shead (s @Size0)

{-# TOTAL tailInf #-}
tailInf :: forall a. StreamInf a -> StreamInf a
tailInf (CoInf s) = CoInf (\ @i -> tailS @(SizeUp i) @i (s @(SizeUp i)))

{-# COINDUCTIVE UStream #-}
data UStream a = USCons a (UStream a)

{-# TOTAL ushead #-}
ushead :: UStream a -> a
ushead (USCons x _) = x

{-# TOTAL ustail #-}
ustail :: UStream a -> UStream a
ustail (USCons _ xs) = xs

{-# TOTAL transEq #-}
transEq :: (a :~: b) -> (b :~: c) -> (a :~: c)
transEq Refl Refl = Refl

{-# COINDUCTIVE Bisim #-}
data Bisim (i :: Size) a (xs :: UStream a) (ys :: UStream a) =
  Bisim
    { headEq    :: ushead xs :~: ushead ys
    , tailBisim :: Delayed i (\j -> Bisim j a (ustail xs) (ustail ys))
    }

{-# TOTAL bisimRefl #-}
bisimRefl :: forall (i :: Size) a (xs :: UStream a). Bisim i a xs xs
bisimRefl = Bisim Refl (delay (\ @j -> bisimRefl @j))

{-# TOTAL bisimTrans #-}
bisimTrans :: forall (i :: Size) a (xs :: UStream a) (ys :: UStream a) (zs :: UStream a).
              Bisim i a xs ys -> Bisim i a ys zs -> Bisim i a xs zs
bisimTrans (Bisim eq1 tl1) (Bisim eq2 tl2) =
  Bisim (transEq eq1 eq2)
        (delay (\ @j -> bisimTrans @j (force @i @j tl1) (force @i @j tl2)))

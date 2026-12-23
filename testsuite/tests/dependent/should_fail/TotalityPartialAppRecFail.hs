{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE RankNTypes #-}
{-# OPTIONS_GHC -Werror=non-total #-}

-- | Negative control: partially applied self-recursive calls whose
-- captured arguments do NOT strictly decrease must stay rejected.
module TotalityPartialAppRecFail where

data Code = CBase | CBox Code

data Wrap a = MkWrap a

{-# TOTAL mapWrap #-}
mapWrap :: (a -> b) -> Wrap a -> Wrap b
mapWrap f (MkWrap x) = MkWrap (f x)

{-# TOTAL badPartialSame #-}
badPartialSame :: Code -> Int -> Int
badPartialSame CBase n = n
badPartialSame c@(CBox _) n =
  case mapWrap (badPartialSame c) (MkWrap n) of
    MkWrap r -> r

{-# TOTAL badPartialGrow #-}
badPartialGrow :: Code -> Int -> Int
badPartialGrow CBase n = n
badPartialGrow c@(CBox _) n =
  case mapWrap (badPartialGrow (CBox c)) (MkWrap n) of
    MkWrap r -> r

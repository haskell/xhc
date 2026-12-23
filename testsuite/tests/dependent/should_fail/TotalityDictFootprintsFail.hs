{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}

-- Negative soundness tests for per-method dictionary totality footprints:
-- partial methods, escaping dictionaries, higher-order dictionary consumers,
-- partial branches, rule heads, and bad parameterized instances must stay
-- rejected.
module TotalityDictFootprintsFail where

import TotalityDictFootprintsFailProv

data BadLoop = BadLoop

instance PairOp BadLoop where
  goodOp x = goodOp x
  badOp  _ = Z

{-# TOTAL callBad #-}
callBad :: Nat -> Nat
callBad x = useBad x

{-# TOTAL callHide #-}
callHide :: Nat -> Nat
callHide x = case hideDict @Nat of
  Dict -> goodOp x

{-# TOTAL callApply #-}
callApply :: Nat -> Nat
callApply x = applyDict goodOp x

{-# TOTAL callBranchBad #-}
callBranchBad :: Nat -> Nat
callBranchBad x = branchBad True x

{-# TOTAL callSuperBad #-}
callSuperBad :: Nat -> Nat
callSuperBad x = useSuperBad x

{-# TOTAL callRuled #-}
callRuled :: Nat -> Nat
callRuled x = ruledGood x

{-# TOTAL callParamLoop #-}
callParamLoop :: [BadLoop] -> Nat
callParamLoop xs = goodOp xs

{-# TOTAL callFromIntegralInt #-}
callFromIntegralInt :: Int -> Int
callFromIntegralInt x = fromIntegral x

-- $fMonadIO has DFun-level non-decreasing recursion ($fMonadIO <-> $fApplicativeIO),
-- so even projecting only fmap via Monad must stay rejected.
{-# TOTAL callFmapViaMonadIO #-}
callFmapViaMonadIO :: (a -> b) -> IO a -> IO b
callFmapViaMonadIO = mapViaMonadIO

mapViaMonadIO :: Monad m => (a -> b) -> m a -> m b
mapViaMonadIO = fmap

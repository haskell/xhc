{-# LANGUAGE DependentTypes #-}

-- Client consuming imported per-method dictionary footprints and DFun
-- summaries at both -O0 and -O1.
module TotalityDictFootprintsCrossMod where

import TotalityDictFootprintsProv

data Bit = B0 | B1

instance PairOp Bit where
  goodOp B0 = Z
  goodOp B1 = S Z
  badOp  _  = error "partial bit"

instance SubPair Bit where
  subBad _ = error "partial sub bit"

{-# TOTAL useImportedFootprints #-}
useImportedFootprints :: Nat -> [Nat] -> Bit -> [Bit] -> Nat
useImportedFootprints n xs b bs =
  plus (useGood n)
    (plus (useGoodWrap xs)
      (plus (useSuperGood n)
        (plus (useSuperGood xs)
          (plus (sumGoodList xs)
            (plus (useGood b)
              (plus (useGoodWrap bs)
                (plus (useSuperGood b) (sumGoodList bs))))))))

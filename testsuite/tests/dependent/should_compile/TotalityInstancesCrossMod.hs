{-# LANGUAGE DependentTypes #-}

-- Client module consuming imported TotalityDFun and TotalityDefault verdicts.
module TotalityInstancesCrossMod where

import TotalityInstancesCrossModProv

data Bit = B0 | B1

instance MyEq Bit where
  meq B0 B0 = True
  meq B1 B1 = True
  meq _  _  = False

useImported :: List Nat -> Nat -> Bit -> Bool
useImported xs n b = case plus (sz xs) (goodOp n) of
  Z   -> mneq n n
  S _ -> mneq b b

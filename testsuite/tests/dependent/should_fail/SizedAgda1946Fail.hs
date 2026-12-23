{-# LANGUAGE DependentTypes, SizedTypes #-}
module SizedAgda1946Fail where

import GHC.Size

-- Agda #1946: contravariant Size parameter on an inductive datatype must fail.
data U (i :: Size) = MkU (Delayed i (\j -> U j))

-- Non-strictly-positive sized datatype must fail.
data BadPos (i :: Size) = MkBadPos (BadPos i -> Int)

-- Inductive recursive occurrence without strict size decrease must fail.
data BadRec (i :: Size) = MkBadRec (BadRec i)

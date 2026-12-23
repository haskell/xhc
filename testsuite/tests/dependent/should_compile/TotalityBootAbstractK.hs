{-# LANGUAGE DependentTypes #-}
module TotalityBootAbstractK where

import TotalityBootAbstractT

data K = MkK T | Other

{-# TOTAL depth #-}
depth :: K -> Nat
depth (MkK t) = S (size t)
depth Other   = Z

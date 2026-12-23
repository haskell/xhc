{-# LANGUAGE DependentTypes #-}
-- K is abstract here. It occurs only in strictly positive positions, also in an
-- argument of another datatype and as the result of a function.
module TotalityBootAbstractT where

import {-# SOURCE #-} TotalityBootAbstractK

data Nat = Z | S Nat

data T = Leaf | Node K T | Opt (Maybe K) | Fun (Nat -> K)

{-# TOTAL size #-}
size :: T -> Nat
size Leaf       = Z
size (Node _ t) = S (size t)
size (Opt _)    = Z
size (Fun _)    = Z

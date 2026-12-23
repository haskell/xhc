{-# LANGUAGE DependentTypes #-}
-- K, M and KC are abstract here.
module TotalityBootAbstractFailT where

import Data.Type.Equality ((:~:))
import {-# SOURCE #-} TotalityBootAbstractFail

type Falso = Int :~: Bool

-- The negative occurrence is visible, but not that K holds T.
data T = C (K -> Falso)

-- The negative occurrence is in the hidden definition of M.
data TM = CM M

-- The abstract type is a class.
data TC = CC (forall a. KC a => a -> Falso)

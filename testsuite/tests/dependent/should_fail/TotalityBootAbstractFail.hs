{-# LANGUAGE DependentTypes #-}
-- A type that is abstract in a boot file can hide one half of a negative
-- cycle. Every proof below loops. The proofs are in the module of the boot file:
-- while GHC compiles it, the fields of T can still refer to the abstract types.
module TotalityBootAbstractFail where

import Data.Kind (Type)
import TotalityBootAbstractFailT

data K = MkK T

runK :: K -> Falso
runK k = case k of MkK (C f) -> f k

{-# TOTAL badVisible #-}
badVisible :: Falso
badVisible = runK (MkK (C runK))

data M = MkM (TM -> Falso)

runM :: TM -> Falso
runM t = case t of CM (MkM f) -> f t

{-# TOTAL badHidden #-}
badHidden :: Falso
badHidden = runM (CM (MkM runM))

class KC (a :: Type) where kc :: a -> TC
instance KC TC where kc t = t

runC :: KC a => a -> Falso
runC x = case kc x of CC f -> f x

{-# TOTAL badClass #-}
badClass :: Falso
badClass = runC (CC runC)

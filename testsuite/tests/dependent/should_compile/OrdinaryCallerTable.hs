{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, NoListTuplePuns #-}

-- Another module reduces the tables of OrdinaryCallerTableLib.
module OrdinaryCallerTable where

import Data.Type.Equality ((:~:) (Refl))
import OrdinaryCallerTableLib

shiftReplThere :: forall (c :: Nat) (a :: Tm STy) (e :: Tm SE).
                  shiftRepl c ('Repl a e) :~: 'Repl (shiftTm c a) (shiftTm c e)
shiftReplThere = Refl

substUnderThere :: forall (c :: Nat) (r :: Repl) (b :: Tm STy).
                   substArg c r (Under (Here b)) :~: Under (Here (substTm (S c) (shiftRepl Z r) b))
substUnderThere = Refl

shiftReplZero :: forall (x :: Nat) (y :: Nat).
                 shiftRepl Z ('Repl ('Var x) ('Var y)) :~: 'Repl ('Var (S x)) ('Var (S y))
shiftReplZero = Refl

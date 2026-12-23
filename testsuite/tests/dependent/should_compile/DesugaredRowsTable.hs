{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, NoListTuplePuns #-}

module DesugaredRowsTable where

import Data.Type.Equality ((:~:) (Refl))
import DesugaredRowsTableBase
import DesugaredRowsTableLib

substUnder :: forall (c :: Nat) (r :: Repl) (b :: Tm STy).
              substArg c r ('Under ('Here b)) :~: 'Under ('Here (substTm ('S c) (shiftRepl 'Z r) b))
substUnder = Refl

substVarHit :: forall (n :: Nat). substTm 'Z ('Repl n) ('Var @STy 'Z) :~: 'Var n
substVarHit = Refl

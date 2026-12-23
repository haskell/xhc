{-# LANGUAGE DependentTypes, NoListTuplePuns #-}

-- A mutually recursive group of indexed functions. No type in this module
-- uses them, so GHC builds their tables after the Simplifier. At -O1 the
-- final Core does not compile to rows, and the rows come from desugared
-- Core.
module DesugaredRowsTableLib where

import GHC.List (List)
import DesugaredRowsTableBase

substTm :: forall {s :: Sort}. Nat -> Repl -> Tm s -> Tm s
substTm c r (Var x) = Var (substVar r (thick c x))
substTm c r (Con as) = Con (substArgs c r as)

substArgs :: forall {fs :: List Field}. Nat -> Repl -> Args fs -> Args fs
substArgs _ _ ANil = ANil
substArgs c r (ACons a as) = ACons (substArg c r a) (substArgs c r as)

substArg :: forall {f :: Field}. Nat -> Repl -> Arg f -> Arg f
substArg c r (Here t) = Here (substTm c r t)
substArg c r (Under a) = Under (substArg (S c) (shiftRepl Z r) a)

{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, NoListTuplePuns #-}
-- An ordinary function (shiftRepl) calls a function of the same module
-- that gets an indexed table (shiftTm). substArg calls shiftRepl. The
-- module itself reduces shiftRepl and substArg, so the early pass builds
-- all the tables.
module OrdinaryCallerTableLib where
import GHC.List (List)
import Data.Type.Equality ((:~:) (Refl))
data Nat = Z | S Nat
data Sort = STy | SE
data Field = FOne Sort | FUnder Field
data Tm (s :: Sort) where
  Var :: Nat -> Tm s
  Con :: Args fs -> Tm s
data Args (fs :: List Field) where
  ANil :: Args []
  ACons :: Arg f -> Args fs -> Args (f : fs)
data Arg (f :: Field) where
  Here :: Tm s -> Arg (FOne s)
  Under :: Arg f -> Arg (FUnder f)
data Repl = Repl (Tm STy) (Tm SE)
shiftVar :: Nat -> Nat -> Nat
shiftVar Z x = S x
shiftVar (S c) Z = Z
shiftVar (S c) (S x) = S (shiftVar c x)
shiftTm :: forall {s :: Sort}. Nat -> Tm s -> Tm s
shiftTm c (Var x) = Var (shiftVar c x)
shiftTm c (Con as) = Con (shiftArgs c as)
shiftArgs :: forall {fs :: List Field}. Nat -> Args fs -> Args fs
shiftArgs _ ANil = ANil
shiftArgs c (ACons a as) = ACons (shiftArg c a) (shiftArgs c as)
shiftArg :: forall {f :: Field}. Nat -> Arg f -> Arg f
shiftArg c (Here t) = Here (shiftTm c t)
shiftArg c (Under a) = Under (shiftArg (S c) a)
shiftRepl :: Nat -> Repl -> Repl
shiftRepl c (Repl a e) = Repl (shiftTm c a) (shiftTm c e)
substTm :: forall {s :: Sort}. Nat -> Repl -> Tm s -> Tm s
substTm c r (Var x) = Var (shiftVar c x)
substTm c r (Con as) = Con (substArgs c r as)
substArgs :: forall {fs :: List Field}. Nat -> Repl -> Args fs -> Args fs
substArgs _ _ ANil = ANil
substArgs c r (ACons a as) = ACons (substArg c r a) (substArgs c r as)
substArg :: forall {f :: Field}. Nat -> Repl -> Arg f -> Arg f
substArg c r (Here t) = Here (substTm c r t)
substArg c r (Under a) = Under (substArg (S c) (shiftRepl Z r) a)
shiftReplHere :: forall (c :: Nat) (a :: Tm STy) (e :: Tm SE).
                 shiftRepl c ('Repl a e) :~: 'Repl (shiftTm c a) (shiftTm c e)
shiftReplHere = Refl
substUnderHere :: forall (c :: Nat) (r :: Repl) (b :: Tm STy).
                  substArg c r (Under (Here b)) :~: Under (Here (substTm (S c) (shiftRepl Z r) b))
substUnderHere = Refl

{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}

-- Unpacking a non-recursive polymorphic function field from a higher-order
-- recursive subterm must not treat applications of that field as subterms.
module TotalityHoRecSoundnessFail where

import Data.Kind (Type)

data Nat = Zero | Succ Nat

data Sneaky = Leaf | MkSneaky (forall a. a -> a) (Nat -> Sneaky)

finite :: Sneaky
finite = MkSneaky (\x -> x) (\_ -> MkSneaky (\x -> x) (\_ -> Leaf))

{-# TOTAL loop #-}
loop :: Sneaky -> Nat
loop Leaf = Zero
loop s@(MkSneaky _ f) = case f Zero of
  Leaf             -> Zero
  MkSneaky idFun _ -> loop (idFun s)

{-# TOTAL loopLet #-}
loopLet :: Sneaky -> Nat
loopLet Leaf = Zero
loopLet s@(MkSneaky _ f) = case f Zero of
  Leaf             -> Zero
  MkSneaky idFun _ -> let r = idFun s in loopLet r

-- Kind-dependent GADT with existential CoVar: aligning fields with
-- dataConRepArgTys must strip dataConExTyCoVars so idFun is not paired with
-- the following higher-order recursive field.
data Bad :: forall k. k -> Type where
  BadLeaf :: Bad a
  MkBad   :: (forall x. x -> x) -> (Int -> Bad 'True) -> Bad 'True

{-# TOTAL loopKind #-}
loopKind :: Bad 'True -> Int
loopKind BadLeaf         = 0
loopKind b@(MkBad idF _) = loopKind (idF b)

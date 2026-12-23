{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}

module RetainedConBeforeVarGadt where

import Data.Kind (Type)

data E = EA | EB E | EC Bool

data Edge :: E -> E -> Type where
  StepB :: Edge (EB x) x

data Act :: E -> Type where
  AtA :: Act EA
  Through :: Edge e sub -> Act sub -> Act e

f :: foreach (e :: E) -> Act e -> ()
f EA AtA = ()
f e (Through edge sub) = case edge of
  StepB -> case e of
    EB x -> f x sub

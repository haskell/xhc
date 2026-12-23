{-# LANGUAGE DependentTypes, DoAndIfThenElse, LambdaCase, NoListTuplePuns, UnicodeSyntax #-}
module TypePromotedSugarPrint where

-- Keep the comment, layout, and promoted constructor tick.
type Choice b = if b
  then Int  -- true branch
  else Bool

type Explicit b = if b; then Int; else Bool

type Left = ((True :) {- operand -} [False])
type Right = ((: ['False]) 'True)

type Case b = (\case
  True → False
  False -> True) b

type Cases b x = (\cases { True y -> y; False _ -> False }) b x

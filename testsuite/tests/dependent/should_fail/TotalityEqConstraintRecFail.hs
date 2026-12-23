{-# LANGUAGE DependentTypes #-}

-- Non-decreasing recursion and non-total evidence under an equality constraint
-- must remain rejected as non-total.
module TotalityEqConstraintRecFail where

data Tree = Leaf | Node Tree Tree

{-# TOTAL badEqSelf #-}
badEqSelf :: forall a. (a ~ Bool) => Tree -> a
badEqSelf Leaf       = True
badEqSelf (Node l r) = badEqSelf (Node l r)

{-# TOTAL badEqLoop #-}
badEqLoop :: forall a. (a ~ Bool) => Tree -> a
badEqLoop t = badEqLoop t

{-# TOTAL badEqGrow #-}
badEqGrow :: forall a. (a ~ Bool) => Tree -> a
badEqGrow Leaf       = badEqGrow (Node Leaf Leaf)
badEqGrow (Node l _) = badEqGrow l

{-# TOTAL badEqEvidence #-}
badEqEvidence :: forall a. (a ~ Bool) => Tree -> a
badEqEvidence Leaf       = error "boom"
badEqEvidence (Node l r) = badEqEvidence l && badEqEvidence r

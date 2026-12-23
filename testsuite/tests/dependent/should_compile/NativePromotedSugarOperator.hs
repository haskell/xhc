{-# LANGUAGE DependentTypes #-}
module NativePromotedSugarOperator where

infixr 2 <||>
infixr 3 <&&>

-- Export the checked equations through the implicit export list.
(<||>) :: Bool -> Bool -> Bool
False <||> y = y
True  <||> _ = True

(<&&>) :: Bool -> Bool -> Bool
False <&&> _ = False
True  <&&> y = y

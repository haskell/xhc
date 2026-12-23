{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module TypePromotedListSugarPrint where

type Ascending = [False {- lower bound -} .. True]
type Descending = [True, False .. {- limit -} False]

type Pick b xs = [ b                -- result
                 | Just flag <- xs  -- generator
                 , flag             -- guard
                 ]

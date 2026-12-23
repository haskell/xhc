{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE LinearTypes #-}
{-# LANGUAGE OverloadedRecordDot #-}
module RetainedHieScope where

data Flag (b :: Bool) where
  Yes :: Flag True
  No :: Flag False

linearFlag :: foreach (b %1 :: Bool) -> Flag b
linearFlag True = Yes
linearFlag False = No

ordinaryFlag :: foreach (b :: Bool) -> Flag b
ordinaryFlag True = Yes
ordinaryFlag False = No

keepFlag :: foreach (key :: Bool) (value :: Flag key) -> Flag key
keepFlag _ value = value

data Row = Row { tag :: Bool, item :: Flag tag }

project :: foreach (row :: Row) -> Flag (tag row)
project row = row.item

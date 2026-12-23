module LogicalIndexedDecisionData (Dec (..)) where

import Data.Void (Void)

data Dec p = Yes p | No (p -> Void)

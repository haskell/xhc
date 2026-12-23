{-# LANGUAGE DependentTypes #-}
module TotalityBootAbstractFail where

import Data.Kind (Type)

data K
data M
class KC (a :: Type)

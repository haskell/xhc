{-# LANGUAGE DependentTypes #-}
module TotalityBootAbstract where

import TotalityBootAbstractK
import TotalityBootAbstractT

{-# TOTAL two #-}
two :: Nat
two = depth (MkK (Node Other (Opt (Just Other))))

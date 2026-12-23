{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE NoListTuplePuns #-}

module PartialPromotedCtorIface where

import PartialPromotedCtorIfaceDefs

use :: Star TStep (Node Z Z) (Node Z Z)
use = liftNode Z StarRefl

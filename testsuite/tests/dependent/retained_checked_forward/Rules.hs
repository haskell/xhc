{-# OPTIONS_GHC -Wno-orphans #-}
module Rules () where

import Callee (produce, wrong)

{-# RULES "change-produce" forall v. produce v = wrong v #-}

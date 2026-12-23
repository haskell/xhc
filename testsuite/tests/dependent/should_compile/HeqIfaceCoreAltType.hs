{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# OPTIONS_GHC -O1 #-}

module HeqIfaceCoreAltType (use) where

import Data.Type.Equality ((:~~:))
import HeqIfaceCoreAltTypeLib (heqDict)

use :: forall a (x :: a). x :~~: x
use = heqDict @a @a @x @x

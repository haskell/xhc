{-# LANGUAGE GAcoDTs #-}

module GAcoDTsImportedWarmBoot where

import {-# SOURCE #-} BootProvider (Stream(Cons), hd, tl)
import BootWitness ()

foreignProducer :: a -> Stream a
hd (foreignProducer x) = x
tl (foreignProducer x) = foreignProducer x

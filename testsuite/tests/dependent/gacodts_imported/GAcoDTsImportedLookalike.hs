{-# LANGUAGE GAcoDTs #-}

module GAcoDTsImportedLookalike where

import Lookalike (hd)
import Provider (Stream(Cons), tl)

foreignProducer :: a -> Stream a
hd (foreignProducer x) = x
tl (foreignProducer x) = foreignProducer x

{-# LANGUAGE GAcoDTs #-}

module GAcoDTsImportedReadOnly where

import Provider (Sealed, first, rest)

foreignProducer :: a -> Sealed a
first (foreignProducer x) = x
rest (foreignProducer x) = foreignProducer x

{-# LANGUAGE GAcoDTs #-}
{-# LANGUAGE MagicHash #-}

module GAcoDTsUnlifted where

import GHC.Exts (Int#)

data UnliftedObservation where
  observe :: UnliftedObservation -> Int#

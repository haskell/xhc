{-# LANGUAGE DependentTypes, GAcoDTs, SizedTypes #-}

module GAcoDTsSizedRecursion where

import GHC.Size

data SizedStream (s :: ExtSize) a where
  shead :: SizedStream s a -> a
  stail :: SizedStream s a -> Delayed s (\j -> SizedStream (Fin j) a)

{-# TOTAL repeatS #-}
repeatS :: forall (i :: Size) a. a -> SizedStream (Fin i) a
shead (repeatS x) = x
stail (repeatS x) = delay @(Fin i) (\ @j -> repeatS @j x)

{-# TOTAL repeatBad #-}
repeatBad :: forall (i :: Size) a. a -> SizedStream (Fin i) a
shead (repeatBad x) = x
stail (repeatBad x) = stail (repeatBad @i x)

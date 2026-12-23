{-# LANGUAGE DependentTypes, SizedTypes, ScopedTypeVariables, TypeApplications, GADTs, StrictData #-}
{-# OPTIONS_GHC -fwrite-totality #-}
module SizedIfaceProvider
  ( SList(..)
  , Stream(..)
  , headS
  , tailS
  , repeatS
  , sLength
  ) where

import GHC.Size

data SList (i :: Size) a where
  SNil  :: forall (i :: Size) a. SList i a
  SCons :: forall (i :: Size) (j :: Size) a. (j <# i) => a -> SList j a -> SList i a

-- Under StrictData, Delayed recursive fields remain valid because Delayed
-- encapsulates an updatable thunk.
{-# COINDUCTIVE Stream #-}
data Stream (i :: Size) a = MkStream
  { shead :: a
  , stail :: Delayed i (\j -> Stream j a)
  }

{-# TOTAL headS #-}
headS :: forall (i :: Size) a. Stream i a -> a
headS (MkStream x _) = x

{-# TOTAL tailS #-}
tailS :: forall (i :: Size) (j :: Size) a. (j <# i) => Stream i a -> Stream j a
tailS (MkStream _ d) = force @i @j d

{-# TOTAL repeatS #-}
repeatS :: forall (i :: Size) a. a -> Stream i a
repeatS x = MkStream x (delay (\ @j -> repeatS @j x))

{-# TOTAL sLength #-}
sLength :: forall (i :: Size) a. SList i a -> Int
sLength SNil            = 0
sLength (SCons @_ @j _ xs) = 1 + sLength @j xs

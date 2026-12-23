{-# LANGUAGE DependentTypes, SizedTypes, ScopedTypeVariables, TypeApplications #-}
module SizedEvensFail where

import GHC.Size

{-# COINDUCTIVE Stream #-}
data Stream (i :: Size) a = SCons
  { shead :: a
  , stail :: Delayed i (\j -> Stream j a)
  }

tailS :: forall (i :: Size) (j :: Size) a. (j <# i) => Stream i a -> Stream j a
tailS s = force @i @j (stail s)

-- evens cannot preserve the stream size index without losing productivity.
{-# TOTAL evens #-}
evens :: forall (i :: Size) a. Stream i a -> Stream i a
evens s = SCons (shead s) (delay (\ @j -> evens @j (tailS @j @j (tailS @i @j s))))

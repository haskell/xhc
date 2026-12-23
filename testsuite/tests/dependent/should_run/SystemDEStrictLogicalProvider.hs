{-# LANGUAGE BangPatterns, CPP, DependentTypes, LogicalTypes #-}
module SystemDEStrictLogicalProvider
  (logicalForward, programmaticForced, programmaticLazy, ordinaryForced, ordinaryLazy) where

import GHC.TerminationMode (L, P)

#if defined(STRICT_RETAINED) || defined(BANG_RETAINED)
import Data.Proxy (Proxy(..))

retained :: foreach (value %L :: Bool) -> Proxy value
#if defined(BANG_RETAINED)
retained !value = Proxy
#else
retained value = Proxy
#endif
#endif

{-# NOINLINE logicalSink #-}
logicalSink :: Bool %L -> Bool
logicalSink value = not value

{-# NOINLINE logicalForward #-}
logicalForward :: Bool %L -> Bool
#if defined(EXPLICIT_BANG)
logicalForward (!value) = logicalSink value
#elif defined(LAZY_LOGICAL)
logicalForward (~value) = logicalSink value
#else
logicalForward (value) = logicalSink value
#endif

{-# NOINLINE programmaticForced #-}
programmaticForced :: Bool %P -> Bool
programmaticForced _unused = True

{-# NOINLINE programmaticLazy #-}
programmaticLazy :: Bool %P -> Bool
programmaticLazy ~_unused = True

{-# NOINLINE ordinaryForced #-}
ordinaryForced :: Bool -> Bool
ordinaryForced _unused = True

{-# NOINLINE ordinaryLazy #-}
ordinaryLazy :: Bool -> Bool
ordinaryLazy ~_unused = True

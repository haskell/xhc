{-# LANGUAGE CPP, DataKinds, DependentTypes, PartialTypeSignatures, ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications, TypeFamilies #-}
module NatNativeModeClient where

import NativeNatProvider (transport)
import NativeNatSchema (Append, Cells, Count(..))

type family Opaque (n :: Count) :: Count

#if defined(PROGRAMMATIC)
use :: forall (n :: Count). Cells (Append n 'Empty) Int -> Cells n Int
use = transport @n @Int
#elif defined(OPEN_FAMILY)
use :: Cells (Append (Opaque 'Empty) 'Empty) Int -> Cells (Opaque 'Empty) Int
use = transport @(Opaque 'Empty) @Int
#elif defined(WILDCARD)
use :: Cells 'Empty Int -> Cells 'Empty Int
use = transport @_ @Int
#elif defined(OMITTED)
use :: Cells 'Empty Int -> Cells 'Empty Int
use = transport
#else
use :: Cells 'Empty Int -> Cells 'Empty Int
use = transport @'Empty @Int
#endif

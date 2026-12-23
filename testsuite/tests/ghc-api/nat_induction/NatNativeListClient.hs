{-# LANGUAGE CPP, DataKinds, DependentTypes, LogicalTypes, GADTs, ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications, TypeFamilies, TypeOperators #-}
#ifdef NO_PUNS
{-# LANGUAGE NoListTuplePuns #-}
#endif
module Main (main) where

import GHC.TerminationMode (L)
import GHC.Tuple (Unit)
import GHC.Types (List)
import NativeNatSchema (AppendBits)
import NatNativeListTransport (transport)

data Signal (b :: Bool) where
  On :: Signal 'True
  Off :: Signal 'False

#ifdef NO_PUNS
type EmptyTrace = ([] :: List Bool)
#else
type EmptyTrace = ('[] :: List Bool)
#endif

data Trace (bs :: List Bool) where
  End :: Trace EmptyTrace
  Entry :: Signal b -> Trace bs -> Trace (b : bs)

values :: Trace bs -> List Bool
values End = []
values (Entry On rest) = True : values rest
values (Entry Off rest) = False : values rest

{-# NOINLINE relay #-}
relay :: forall (xs %L :: List Bool). Trace (AppendBits xs EmptyTrace) -> Trace xs
relay = transport @xs @Trace

#ifdef NO_PUNS
lexical :: forall (b %L :: Bool). Trace [b] -> Trace [b]
lexical = relay @[b]
#else
lexical :: forall (b %L :: Bool). Trace '[b] -> Trace '[b]
lexical = relay @'[b]
#endif

main :: IO Unit
main = print (values trace, values (lexical @'False (Entry Off End)))
  where
#ifdef NO_PUNS
    trace = relay @[False, True] (Entry Off (Entry On End))
#else
    trace = relay @('False ': 'True ': '[]) (Entry Off (Entry On End))
#endif

#ifdef PROGRAMMATIC_TAIL
badTail :: forall (bs :: List Bool). Trace (AppendBits ('False ': bs) '[]) -> Trace ('False ': bs)
badTail = relay @('False ': bs)
#endif

#ifdef PUNNED_NIL
badNil :: Trace EmptyTrace
badNil = relay @[] End
#endif

#ifdef PARTIAL_BIT
type family Unknown :: Bool
badHead :: Trace '[Unknown]
badHead = relay @'[Unknown] (error "unknown bit")
#endif

{-# LANGUAGE DependentTypes, SizedTypes, ScopedTypeVariables, TypeApplications, GADTs #-}
{-# OPTIONS_GHC -fwrite-totality #-}
module SizedExtIfaceProvider where

import GHC.Size

data ExtList (s :: ExtSize) a where
  ENil  :: forall (s :: ExtSize) a. ExtList s a
  ECons :: forall (s :: ExtSize) (j :: Size) a. (j <# s) => a -> ExtList (Fin j) a -> ExtList s a

{-# COINDUCTIVE ExtStream #-}
data ExtStream (s :: ExtSize) a = ESStream
  { esHead :: a
  , esTail :: Delayed s (\j -> ExtStream (Fin j) a)
  }

{-# TOTAL extTailInf #-}
extTailInf :: forall a. ExtStream Infty a -> ExtStream Infty a
extTailInf s = closeCo @(\t -> ExtStream t a) (\ @i -> force @Infty @i (esTail s))

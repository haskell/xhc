{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wnon-total-bindings #-}

module NativeTotalityRecomp where

import NativeTotalityRecompProv

usePred :: Nat -> Nat
usePred n = predN n

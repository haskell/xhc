{-# LANGUAGE DependentTypes #-}
module NativeRetainedFamilyBadEquality where

import NativeRetainedFamilyProvider

data At (evidence :: Evidence False) = At

bad :: At ('Equal @False True)
bad = At

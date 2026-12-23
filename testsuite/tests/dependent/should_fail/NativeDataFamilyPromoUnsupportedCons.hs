{-# LANGUAGE DataKinds, DependentTypes, GADTs, ListTuplePuns, TypeFamilies #-}
module NativeDataFamilyPromoUnsupportedCons where
import TupleProvider
context :: At ('MkC 'True)
context = At

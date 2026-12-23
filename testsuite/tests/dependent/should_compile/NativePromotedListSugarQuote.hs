{-# LANGUAGE DependentTypes, NoListTuplePuns, TemplateHaskell #-}
module NativePromotedListSugarQuote where

import Data.Type.Equality ((:~:)(Refl))
import GHC.Tuple (Tuple3)
import Language.Haskell.TH (Dec(TySynD), Info(TyConI), pprint, reify)

type QuotedRange = $([t| [True, False .. False] |])
type QuotedList = $([t| [b | b <- [False .. True], b] |])

$(pure [])

type ReifiedList = $(do
  info <- reify ''QuotedList
  case info of
    TyConI (TySynD _ [] rhs) -> pure rhs
    _ -> fail ("Expected a synonym for QuotedList, got: " ++ pprint info))

checks :: Tuple3 (QuotedRange :~: [True,False]) (QuotedList :~: [True])
                 (ReifiedList :~: [True])
checks = (Refl, Refl, Refl)

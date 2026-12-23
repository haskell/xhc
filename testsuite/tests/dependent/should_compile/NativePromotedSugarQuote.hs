{-# LANGUAGE DependentTypes, LambdaCase, NoListTuplePuns, TemplateHaskell #-}
module NativePromotedSugarQuote where

import Data.List (isInfixOf)
import Data.Type.Equality ((:~:)(Refl))
import GHC.Tuple (Tuple7)
import Language.Haskell.TH (Dec(TySynD), Info(TyConI), Type(CaseT), pprint, reify)

-- A type quotation can return the ordinary TH representation for the
-- desugared expression. It need not preserve the spelling of the source.
type QuotedIf = $(do
  ty <- [t| if False then False else True |]
  case ty of
    CaseT _ [_, _] | "case " `isInfixOf` pprint ty -> pure ty
    _ -> fail ("Expected a Boolean case, got: " ++ pprint ty))

type QuotedLeft = $([t| ((True :) [False]) |])
type QuotedRight = $([t| ((: [False]) True) |])
-- The written binder has the same spelling as the fresh section binder.
type QuotedCapture = $([t| ((\_section -> (_section :) [False]) True) |])
type QuotedCase = $([t| ((\_lambda_case1 ->
  (\case { True -> False; False -> _lambda_case1 }) False) True) |])
type QuotedCases = $([t| ((\cases { True x -> x; False _ -> False }) True True) |])

$(pure [])

-- Reify the checked declaration, then use its body in a new splice.
type ReifiedIf = $(do
  info <- reify ''QuotedIf
  case info of
    TyConI (TySynD _ [] rhs) -> pure rhs
    _ -> fail ("Expected a synonym for QuotedIf, got: " ++ pprint info))

checks :: Tuple7 (QuotedIf :~: True) (QuotedLeft :~: [True,False])
                 (QuotedRight :~: [True,False]) (QuotedCapture :~: [True,False])
                 (QuotedCase :~: True) (QuotedCases :~: True) (ReifiedIf :~: True)
checks = (Refl, Refl, Refl, Refl, Refl, Refl, Refl)

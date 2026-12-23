{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, FlexibleContexts, GADTs, LinearTypes, ScopedTypeVariables, TemplateHaskell, TypeAbstractions, TypeApplications #-}
-- | Reify and splice back retained types containing scoped dictionaries,
-- class method applications (unary, curried binary operator, superclass,
-- ambiguous multi-dictionary, and ClassMethodHeaders), local and external
-- TermAppTy/TermVarTy, certified T:f and uninterpreted U:f applications,
-- and reifyType on a vacuous retained constructor.
module Main where

import Data.Proxy (Proxy(..))
import GHC.Matchability (U)
import Language.Haskell.TH
import qualified ThReifyRetainedAppsLib as Lib
import ThReifyRetainedAppsLib
  ( AnyTag(..), Choose(..), Convert(..), First(..), Nat(..), Op(..)
  , Stored(..), SuperChoose, Tag(..), VacStrict(..), Vec(..)
  , add, ambigConvertTagged, chooseTagged, eqTagged, headerMethodTagged
  , localCallbackApp, localCurriedApp, partialNat, superChooseTagged
  , uninterpApp, vappend )

-- External opaque constant and opaque function usages in types.
extOpaqueConst :: AnyTag Lib.opConst
extOpaqueConst = AnyTag 12

extOpaqueFn :: Stored Lib.opFn
extOpaqueFn = Stored

extOpaqueApp :: foreach (x :: Bool) -> Tag ((Lib.opFn :: Bool %U -> Bool) x)
extOpaqueApp _ = Tag 13

$(pure [])

$(do
  -- Verify chooseTagged reifies cleanly without spurious AppKindT.
  VarI _ chooseTy _ <- reify 'chooseTagged
  case chooseTy of
    ForallT [_] [_] (ForEachT Nothing _ _ _ (AppT (ConT _) (AppT (VarT m) (IndexVarT _))))
      | m == 'choose -> pure ()
    _ -> fail ("Unexpected chooseTagged type: " ++ show chooseTy)

  -- Verify ambigConvertTagged preserves AppKindT for disambiguation.
  VarI _ ambigTy _ <- reify 'ambigConvertTagged
  let hasAppKind (AppKindT _ _) = True
      hasAppKind (AppT a b) = hasAppKind a || hasAppKind b
      hasAppKind (ForallT _ _ t) = hasAppKind t
      hasAppKind (ForEachT _ _ _ d b) = hasAppKind d || hasAppKind b
      hasAppKind _ = False
  if hasAppKind ambigTy
    then pure ()
    else fail ("Expected AppKindT in ambigConvertTagged: " ++ show ambigTy)

  -- Verify reifyType on MkVacStrict preserves ForEachT.
  vacTy <- reifyType 'MkVacStrict
  case vacTy of
    ForEachT Nothing _ _ _ _ -> pure ()
    _ -> fail ("Expected ForEachT from reifyType 'MkVacStrict: " ++ show vacTy)

  let reSplice0 orig newStr = do
        VarI _ ty _ <- reify orig
        let nm = mkName newStr
        pure [SigD nm ty, ValD (VarP nm) (NormalB (VarE orig)) []]
      reSplice1 orig newStr = do
        VarI _ ty _ <- reify orig
        let nm = mkName newStr
            x  = mkName "x"
        pure [SigD nm ty, FunD nm [Clause [VarP x] (NormalB (AppE (VarE orig) (VarE x))) []]]
      reSplice2 orig newStr = do
        VarI _ ty _ <- reify orig
        let nm = mkName newStr
            x  = mkName "x"
            y  = mkName "y"
        pure [SigD nm ty, FunD nm [Clause [VarP x, VarP y] (NormalB (AppE (AppE (VarE orig) (VarE x)) (VarE y))) []]]
      reSpliceHeader orig newStr = do
        VarI _ ty _ <- reify orig
        let nm = mkName newStr
            a  = mkName "a"
            b  = mkName "b"
            x  = mkName "x"
        pure [SigD nm ty, FunD nm [Clause [InvisP (VarT a), InvisP (VarT b), VarP x]
          (NormalB (AppE (AppTypeE (AppTypeE (VarE orig) (VarT a)) (VarT b)) (VarE x))) []]]

  fmap concat $ sequence
    [ reSplice1 'chooseTagged       "sChoose"
    , reSplice2 'eqTagged           "sEq"
    , reSplice1 'superChooseTagged  "sSuperChoose"
    , reSplice1 'ambigConvertTagged "sAmbigConvert"
    , reSpliceHeader 'headerMethodTagged "sHeaderMethod"
    , reSplice0 'localCallbackApp   "sLocalCb"
    , reSplice0 'localCurriedApp    "sLocalCurried"
    , reSplice0 'extOpaqueConst     "sExtConst"
    , reSplice0 'extOpaqueFn        "sExtFn"
    , reSplice0 'extOpaqueApp       "sExtApp"
    , reSplice0 'vappend            "sVappend"
    , reSplice0 'uninterpApp        "sUninterp"
    ])

vlen :: forall a n. Vec a n -> Int
vlen VNil = 0
vlen (VCons _ xs) = 1 + vlen xs

main :: IO ()
main = do
  print (sChoose True)
  print (sEq True True)
  print (sSuperChoose False)
  print (sAmbigConvert True)
  print (sHeaderMethod @Bool @Int True)
  print (sLocalCb not True)
  print (sLocalCurried (&&) True False)
  print sExtConst
  print sExtFn
  print (sExtApp True)
  print (vlen (sVappend (S Z) (S (S Z)) (VCons (1 :: Int) VNil) (VCons 2 (VCons 3 VNil))))
  print (sUninterp Z == (Proxy :: Proxy (partialNat Z)))

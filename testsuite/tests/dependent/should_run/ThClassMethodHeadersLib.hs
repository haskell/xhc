{-# LANGUAGE ClassMethodHeaders #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}

module ThClassMethodHeadersLib where

import Data.Data (showConstr, toConstr)
import qualified Data.Kind as Kind
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (Lift (..))

-- Source classes with explicit headers to reify.
class SrcBits (b :: Kind.Type) where
  srcBitSize b :: Int

class SrcMix (a :: Kind.Type) (b :: Kind.Type) where
  srcMix b @a :: a -> Int

class SrcShowDef (a :: Kind.Type) where
  srcShowDef a :: Int
  default srcShowDef a :: Show a => Int
  srcShowDef _ = 7

class SrcPolyTag (a :: k -> Kind.Type) where
  srcPolyTag @k a :: Int

class SrcInferredPoly a where
  srcInferredPoly a :: Int -> Int

-- Quoted classes with explicit headers.
quotedClasses :: Q [Dec]
quotedClasses =
  [d|
    class QBits b where
      qBitSize b :: Int

    class QMix a b where
      qMix b @a :: a -> Int

    class QShowDef a where
      qShowDef a :: Int
      default qShowDef a :: Show a => Int
      qShowDef _ = 11

    class QPolyTag (a :: k -> Kind.Type) where
      qPolyTag @k a :: Int

    class QInferredPoly a where
      qInferredPoly a :: Int -> Int
  |]

-- Programmatically constructed class using classMethodHeaderD.
builtClass :: Q [Dec]
builtClass = do
  a <- newName "a"
  b <- newName "b"
  let clsNm = mkName "BuiltMix"
      methNm = mkName "builtMix"
  dec <-
    classD
      (cxt [])
      clsNm
      [PlainTV a BndrReq, PlainTV b BndrReq]
      []
      [ classMethodHeaderD
          [(BndrReq, b), (BndrInvis, a)]
          (sigD methNm [t| $(varT a) -> Int |])
      ]
  pure [dec]

-- Reify a source class, verify ClassMethodHeaderD structure, and splice a
-- renamed clone with the preserved header.
cloneReifiedClass :: Name -> String -> String -> [(BndrVis, String)] -> Q [Dec]
cloneReifiedClass srcCls newClsStr newMethStr expectedHdr = do
  info <- reify srcCls
  case info of
    ClassI (ClassD cxt' _ tvs fds decs) _ -> do
      let newCls = mkName newClsStr
          newMeth = mkName newMethStr
          hasExpected = any (matchesHdr expectedHdr) decs
      if not hasExpected
        then fail ("Missing expected ClassMethodHeaderD on " ++ show srcCls ++ ": " ++ show decs)
        else do
          let decs' = map (renameMeth newMeth) decs
              hasDefaultSig = any isDefaultSig decs'
              defBind =
                [ FunD newMeth [Clause [WildP] (NormalB (LitE (IntegerL 17))) []]
                | hasDefaultSig
                ]
          pure [ClassD cxt' newCls tvs fds (decs' ++ defBind)]
    other -> fail ("Expected ClassI for " ++ show srcCls ++ ", got: " ++ show other)
  where
    isDefaultSig (ClassMethodHeaderD _ (DefaultSigD _ _)) = True
    isDefaultSig (DefaultSigD _ _) = True
    isDefaultSig _ = False
    matchesHdr expH (ClassMethodHeaderD hdr (SigD _ _)) =
      [(v, nameBase n) | (v, n) <- hdr] == expH
    matchesHdr _ _ = False

    renameMeth newMeth (ClassMethodHeaderD hdr (SigD _ ty)) =
      ClassMethodHeaderD hdr (SigD newMeth ty)
    renameMeth newMeth (ClassMethodHeaderD hdr (DefaultSigD _ ty)) =
      ClassMethodHeaderD hdr (DefaultSigD newMeth ty)
    renameMeth _ d = d

-- Verify quoting preserves ClassMethodHeaderD, Data, Lift, and Ppr.
inspectHeaderAst :: Q Exp
inspectHeaderAst = do
  decs <- quotedClasses
  let hdrs =
        [ ([(v, nameBase n) | (v, n) <- hdr], showConstr (toConstr d))
        | ClassD _ _ _ _ body <- decs
        , d@(ClassMethodHeaderD hdr _) <- body
        ]
      sample =
        ClassMethodHeaderD
          [(BndrReq, mkName "b"), (BndrInvis, mkName "a")]
          (SigD (mkName "m") (ConT ''Int))
  lifted <- lift sample
  pure (TupE [Just (LitE (StringL (show hdrs))), Just lifted])

-- Inspect reify on all four source classes (including DefaultSigD header and
-- poly-kinded class omitting inferred kind var).
inspectReifiedHeaders :: Q Exp
inspectReifiedHeaders = do
  infos <- mapM reify [''SrcBits, ''SrcMix, ''SrcShowDef, ''SrcPolyTag, ''SrcInferredPoly]
  let summarize (ClassI (ClassD _ cls _ _ body) _) =
        ( nameBase cls
        , [ ( case inner of
                SigD{} -> "SigD"
                DefaultSigD{} -> "DefaultSigD"
                _ -> "Other"
            , [(v, nameBase n) | (v, n) <- hdr]
            )
          | ClassMethodHeaderD hdr inner <- body
          ]
        )
      summarize other = ("Unexpected", [(show other, [])])
  pure (LitE (StringL (show (map summarize infos))))

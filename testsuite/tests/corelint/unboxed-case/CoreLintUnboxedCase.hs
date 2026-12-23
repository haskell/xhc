{-# LANGUAGE ExplicitNamespaces #-}

module Main (main) where

import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Data.List (isInfixOf)
import System.Environment (getArgs)

import GHC (getSessionDynFlags, runGhc)
import GHC.Builtin.WiredIn.Prim (intPrimTy)
import GHC.Core (Alt(..), AltCon(..), Expr(..))
import GHC.Core.Lint (lintExpr)
import GHC.Core.Type (data ManyTy)
import GHC.Data.Bag (bagToList)
import GHC.Data.FastString (fsLit)
import GHC.Driver.Config.Core.Lint (initLintConfig)
import GHC.Driver.Ppr (showSDoc)
import GHC.Driver.Session (targetPlatform)
import GHC.Types.Id (mkSysLocal)
import GHC.Types.Literal (Literal(LitChar), mkLitInt)
import GHC.Types.Unique (mkLocalUnique)
import GHC.Utils.Outputable (vcat)

main :: IO ()
main = do
    [libdir] <- getArgs
    runGhc (Just libdir) $ do
        flags <- getSessionDynFlags
        let lint = lintExpr (initLintConfig flags [])
            binder = mkSysLocal (fsLit "scrut") (mkLocalUnique 1) ManyTy intPrimTy
            int = mkLitInt (targetPlatform flags)
            caseOf = Case (Lit (int 0)) binder intPrimTy
            alt con = Alt con [] (Lit (int 1))
            zero = alt (LitAlt (int 0))
            one = alt (LitAlt (int 1))
            def = alt DEFAULT

            accept label alts = case lint (caseOf alts) of
                Nothing -> pure ()
                Just errors -> fail (label ++ ": " ++ render errors)
            reject label expected alts = case lint (caseOf alts) of
                Nothing -> fail (label ++ ": Core Lint accepted malformed alternatives")
                Just errors -> unless (expected `isInfixOf` render errors) $
                    fail (label ++ ": " ++ render errors)
            render = showSDoc flags . vcat . bagToList
            badlyOrdered = "Case expression with badly-ordered alternatives"

        liftIO $ do
            accept "ordered literals with DEFAULT" [def, zero, one]
            accept "exhaustive literals without DEFAULT" [zero]
            reject "descending literals" badlyOrdered [def, one, zero]
            reject "duplicate literals" badlyOrdered [def, zero, zero]
            reject "misplaced DEFAULT" "DEFAULT not at the beginning" [zero, def]
            reject "duplicate DEFAULT" "DEFAULT not at the beginning" [def, def, zero]
            reject "Char# pattern on Int# scrutinee"
                "pattern result type doesn't match scrutinee type"
                [def, alt (LitAlt (LitChar 'a'))]

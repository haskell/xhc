{-# LANGUAGE GHC2021, ImplicitPrelude #-}
-- Vendored from aihc-parser 1d4e4eedbd7a8838efe2141a592fd91cc0e3eb54 (src-flat/Aihc/Parser/Internal/Flat/Expr.hs-boot) by utils/vendor-aihc-parser.sh,
-- and patched for xhc to build GHC's syntax tree (see "GHC.Parser.Aihc.Build").
module GHC.Parser.Aihc.Internal.Flat.Expr where

import GHC.Hs (GhcPs, LHsExpr)
import GHC.Parser.Aihc.Internal.Flat.Monad (P)

exprParser :: P (LHsExpr GhcPs)

atomExprParser :: P (LHsExpr GhcPs)

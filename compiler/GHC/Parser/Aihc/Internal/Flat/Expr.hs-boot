{-# LANGUAGE GHC2021, ImplicitPrelude #-}
-- Vendored from aihc-parser 1d4e4eedbd7a8838efe2141a592fd91cc0e3eb54 (src-flat/Aihc/Parser/Internal/Flat/Expr.hs-boot) by utils/vendor-aihc-parser.sh.
-- Do not edit: change aihc-parser and run the script again.
module GHC.Parser.Aihc.Internal.Flat.Expr where

import GHC.Parser.Aihc.Internal.Flat.Monad (P)
import GHC.Parser.Aihc.Syntax (Expr)

exprParser :: P Expr

atomExprParser :: P Expr

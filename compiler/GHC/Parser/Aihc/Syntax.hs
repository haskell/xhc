{-# LANGUAGE GHC2021, ImplicitPrelude #-}
-- Vendored from aihc-parser 1d4e4eedbd7a8838efe2141a592fd91cc0e3eb54 (src/Aihc/Parser/Syntax.hs) by utils/vendor-aihc-parser.sh.
-- Do not edit: change aihc-parser and run the script again.
-- |
--
-- Module      : GHC.Parser.Aihc.Syntax
-- Description : Abstract Syntax Tree
-- License     : Unlicense
--
-- Abstract Syntax Tree (AST) covering Haskell2010 plus all language extensions.
--
-- The 'Data.Data.Data', 'GHC.Generics.Generic', and 'Control.DeepSeq.NFData'
-- instances for the syntax tree are in the public sublibraries
-- @aihc-parser:data@, @aihc-parser:generic@, and @aihc-parser:nfdata@. Add
-- the sublibrary to @build-depends@ and import its module, for example
-- @import GHC.Parser.Aihc.Instances.NFData ()@.
module GHC.Parser.Aihc.Syntax
  ( module GHC.Parser.Aihc.Syntax.Core,
  )
where

import GHC.Parser.Aihc.Syntax.Core (ExtensionSet)
import GHC.Parser.Aihc.Syntax.Core hiding (ExtensionSet (..), PackedSourceSpan)

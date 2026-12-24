{-# LANGUAGE GHC2021, ImplicitPrelude #-}
-- Vendored from aihc-parser 1d4e4eedbd7a8838efe2141a592fd91cc0e3eb54 (src-flat/Aihc/Parser/Flat.hs) by utils/vendor-aihc-parser.sh,
-- and patched for xhc to build GHC's syntax tree (see "GHC.Parser.Aihc.Build").
-- |
-- Module      : GHC.Parser.Aihc.Flat
-- Description : The flat parser of aihc-parser, building GHC's syntax tree
--
-- The flat parser of aihc-parser, patched for xhc: it parses a module
-- straight into GHC's syntax tree, as GHC's parser gives it. The driver
-- uses it with @-fparser=aihc@ (see "GHC.Driver.AihcParser").
module GHC.Parser.Aihc.Flat
  ( -- * Parsing modules
    parseModule,
    ModuleResult (..),
    readModuleHeaderExtensions,

    -- * Configuration
    ParserConfig (..),
    defaultConfig,
  )
where

import Data.Text (Text)
import GHC.LanguageExtensions qualified as LangExt
import GHC.Parser.Aihc (ParserConfig (..), defaultConfig)
import GHC.Parser.Aihc.Internal.Flat
import GHC.Parser.Aihc.Syntax

-- | Parse a module into GHC's syntax tree, given whether each of GHC's
-- language extensions is on.
--
-- After an error in an import or a declaration, the parser continues at the
-- next top-level item. The result has each error, in source order. An error
-- in the module header gives one error.
--
-- This function reads the @LANGUAGE@ and @OPTIONS@ pragmas at the top of the
-- module, and adds their extensions to those of the configuration.
parseModule :: ParserConfig -> (LangExt.Extension -> Bool) -> Text -> ModuleResult
parseModule = flatParseModule

-- | The extension settings of the @LANGUAGE@ and @OPTIONS@ pragmas at the top
-- of a module. The function reads only the start of the source.
readModuleHeaderExtensions :: Text -> [ExtensionSetting]
readModuleHeaderExtensions = flatReadModuleHeaderExtensions

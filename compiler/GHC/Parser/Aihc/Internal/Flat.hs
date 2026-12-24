{-# LANGUAGE GHC2021, ImplicitPrelude #-}
-- Vendored from aihc-parser 1d4e4eedbd7a8838efe2141a592fd91cc0e3eb54 (src-flat/Aihc/Parser/Internal/Flat.hs) by utils/vendor-aihc-parser.sh,
-- and patched for xhc to build GHC's syntax tree (see "GHC.Parser.Aihc.Build").
-- |
-- Module      : GHC.Parser.Aihc.Internal.Flat
-- Description : Entry points of the flat parser
--
-- The flat parser of aihc-parser, patched for xhc: it builds GHC's syntax
-- tree while it parses.
--
-- The parser uses the tokens of "GHC.Parser.Aihc.Internal.Flat.Lexer". These
-- are the tokens of the current lexer before its layout algorithm, without
-- the comments: the flat parser does the layout rule itself.
module GHC.Parser.Aihc.Internal.Flat
  ( ModuleResult (..),
    flatParseModule,
    flatReadModuleHeaderExtensions,
    flatModuleTokens,
    lexFlatTokens,
    Tokens (..),
    tokenCount,
    tokensToList,
  )
where

import Data.Text (Text)
import GHC.Hs (GhcPs, HsModule)
import GHC.LanguageExtensions qualified as LangExt
import GHC.Parser.Aihc (ParserConfig (..))
import GHC.Parser.Aihc.Internal.Flat.Header (flatReadModuleHeaderExtensions)
import GHC.Parser.Aihc.Internal.Flat.Lexer (lexFlatTokens)
import GHC.Parser.Aihc.Internal.Flat.Module (moduleParser)
import GHC.Parser.Aihc.Internal.Flat.Monad (RunFailure (..), runP)
import GHC.Parser.Aihc.Internal.Flat.Tokens (Tokens (..), tokenCount, tokensToList)
import GHC.Parser.Aihc.Syntax

-- | The result of 'flatParseModule'.
data ModuleResult
  = -- | GHC's syntax tree of the module.
    ModuleParsed (HsModule GhcPs)
  | -- | The errors in the module, in source order.
    ModuleErrors [(SourceSpan, Text)]
  | -- | Syntax that the parser cannot give to GHC yet, and what it is.
    ModuleUnsupported Text

-- | Parse a module into GHC's syntax tree, given whether each of GHC's
-- language extensions is on.
--
-- After an error in an import or a declaration, the parser continues at the
-- next top-level item, and the result has each error. An error in the module
-- header gives one error.
flatParseModule :: ParserConfig -> (LangExt.Extension -> Bool) -> Text -> ModuleResult
flatParseModule cfg ghcExts input =
  case runP moduleParser (mkExtensionSet exts) ghcExts (lexFlatTokens (parserSourceName cfg) exts input) of
    Right ([], hsmod) -> ModuleParsed hsmod
    Right (errs, _) -> ModuleErrors errs
    Left (RunSyntaxError failure) -> ModuleErrors [failure]
    Left (RunUnsupported what) -> ModuleUnsupported what
  where
    exts = moduleExtensions cfg input

-- | The tokens that 'flatParseModule' parses: the tokens of the module
-- without comments. The last token is 'TkEOF'.
flatModuleTokens :: ParserConfig -> Text -> Tokens
flatModuleTokens cfg input =
  lexFlatTokens (parserSourceName cfg) (moduleExtensions cfg input) input

-- | The module parser of "Aihc.Parser" reads the LANGUAGE and OPTIONS
-- pragmas of the module header before it lexes the module.
moduleExtensions :: ParserConfig -> Text -> [Extension]
moduleExtensions cfg input =
  applyExtensionSettings
    (applyImpliedExtensions (parserExtensions cfg))
    (flatReadModuleHeaderExtensions input)

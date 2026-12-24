{-# LANGUAGE GHC2021, ImplicitPrelude #-}
-- Vendored from aihc-parser 1d4e4eedbd7a8838efe2141a592fd91cc0e3eb54 (src-flat/Aihc/Parser/Internal/Flat.hs) by utils/vendor-aihc-parser.sh.
-- Do not edit: change aihc-parser and run the script again.
-- |
-- Module      : GHC.Parser.Aihc.Internal.Flat
-- Description : Entry points of the flat parser
--
-- The flat parser is a second parser for the same AST. The test suite
-- runs it next to the megaparsec parser and makes sure that the two parsers
-- agree.
--
-- This module is for the tests and the tools of this repository. It also gives
-- the tokens of the parser. For other code, use "GHC.Parser.Aihc.Flat".
--
-- Each entry point has the same arguments as the entry point of
-- "Aihc.Parser" with the same name, and a result of the same type.
--
-- The parser uses the tokens of "GHC.Parser.Aihc.Internal.Flat.Lexer". These
-- are the tokens of the current lexer before its layout algorithm, without
-- the comments: the flat parser does the layout rule itself.
module GHC.Parser.Aihc.Internal.Flat
  ( flatParseExpr,
    flatParsePattern,
    flatParseType,
    flatParseSignatureType,
    flatParseDecl,
    flatParseModule,
    flatParseModuleImports,
    flatReadModuleHeaderExtensions,
    flatModuleTokens,
    lexFlatTokens,
    lexFlatImportTokens,
    Tokens (..),
    tokenCount,
    tokensToList,
  )
where

import GHC.Parser.Aihc (ParseResult (..), ParserConfig (..))
import GHC.Parser.Aihc.Internal.Flat.Decl (declParser)
import GHC.Parser.Aihc.Internal.Flat.Expr (exprParser)
import GHC.Parser.Aihc.Internal.Flat.Header (flatReadModuleHeaderExtensions)
import GHC.Parser.Aihc.Internal.Flat.Lexer (lexFlatImportTokens, lexFlatTokens)
import GHC.Parser.Aihc.Internal.Flat.Module (moduleImportsParser, moduleParser)
import GHC.Parser.Aihc.Internal.Flat.Monad (P, eofTok, runP)
import GHC.Parser.Aihc.Internal.Flat.Pattern (patternParser)
import GHC.Parser.Aihc.Internal.Flat.Tokens (Tokens (..), tokenCount, tokensToList)
import GHC.Parser.Aihc.Internal.Flat.Type (typeParser, typeSignatureParser)
import GHC.Parser.Aihc.Syntax
import Data.Text (Text)

-- | The flat version of 'GHC.Parser.Aihc.parseExpr'.
flatParseExpr :: ParserConfig -> Text -> ParseResult Expr
flatParseExpr = runEntry (exprParser <* eofTok)

-- | The flat version of 'GHC.Parser.Aihc.parsePattern'.
flatParsePattern :: ParserConfig -> Text -> ParseResult Pattern
flatParsePattern = runEntry (patternParser <* eofTok)

-- | The flat version of 'GHC.Parser.Aihc.parseType'.
flatParseType :: ParserConfig -> Text -> ParseResult Type
flatParseType = runEntry (typeParser <* eofTok)

-- | The flat version of 'GHC.Parser.Aihc.parseSignatureType'.
flatParseSignatureType :: ParserConfig -> Text -> ParseResult Type
flatParseSignatureType = runEntry (typeSignatureParser <* eofTok)

-- | The flat version of 'GHC.Parser.Aihc.parseDecl'.
flatParseDecl :: ParserConfig -> Text -> ParseResult Decl
flatParseDecl = runEntry (declParser <* eofTok)

-- | The flat version of 'GHC.Parser.Aihc.parseModule'.
--
-- After an error in an import or a declaration, the parser continues at the
-- next top-level item. The result has each error, in source order, and a
-- module with the items that the parser could read. An error in the module header
-- gives one error and an empty module.
flatParseModule :: ParserConfig -> Text -> ([(SourceSpan, Text)], Module)
flatParseModule cfg input =
  case runTokens moduleParser exts (lexFlatTokens (parserSourceName cfg) exts input) of
    ParseOk result -> result
    ParseErr errs -> (errs, emptyModule)
  where
    exts = moduleExtensions cfg input
    emptyModule =
      Module
        { moduleSourceSpan = noSourceSpan,
          moduleHead = Nothing,
          moduleLanguagePragmas = [],
          moduleImports = [],
          moduleDecls = []
        }

-- | Parse the module header and the imports of a module. The parser stops
-- at the first item of the module body that is not an import, thus it does
-- not find errors in the declarations.
--
-- For a module that 'GHC.Parser.Aihc.parseModule' parses without errors, the
-- result is the same as 'moduleHead' and 'moduleImports' of the module.
--
-- The lexer stops after the imports (see 'lexFlatImportTokens'), thus this
-- function does not lex the declarations.
flatParseModuleImports :: ParserConfig -> Text -> ParseResult (Maybe ModuleHead, [ImportDecl])
flatParseModuleImports cfg input =
  runTokens moduleImportsParser exts (lexFlatImportTokens (parserSourceName cfg) exts input)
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

runEntry :: P a -> ParserConfig -> Text -> ParseResult a
runEntry parser cfg input =
  runTokens parser exts (lexFlatTokens (parserSourceName cfg) exts input)
  where
    exts = applyImpliedExtensions (parserExtensions cfg)

-- | Run a parser on the tokens of the lexer.
runTokens :: P a -> [Extension] -> Tokens -> ParseResult a
runTokens parser exts tokens =
  case runP parser (mkExtensionSet exts) tokens of
    Right value -> ParseOk value
    Left failure -> ParseErr [failure]

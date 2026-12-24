{-# LANGUAGE GHC2021, ImplicitPrelude #-}

-- | The lexer exports of aihc-parser's @Aihc.Parser.Internal.Testing@, which
-- the flat parser uses. The original module also exports the megaparsec
-- token parsers, which xhc does not vendor.
module GHC.Parser.Aihc.Internal.Testing
  ( LexToken (..),
    LexTokenKind (..),
    TokenOrigin (..),
    lexModuleTokens,
    lexTokens,
    readModuleHeaderExtensions,
    scanRawTokens,

    -- * Parts of the header reader for the flat header scanner
    parsePragmaType,
    parseControlPragma,

    -- * Parts of the layout algorithm for the flat parser
    opensModuleBlock,

    -- * Parts of the lexer for the flat lexer
    LexerEnv (..),
    LexerState (..),
    mkLexerEnv,
    scanOneToken,
    maxFloatExponent,
    isIdentStart,
    isIdentTail,
    isConIdStart,
    isVarIdentifierStartChar,
    isSymbolicOpChar,
    keywordTokenKind,
    reservedOpTokenKind,
    arrowOpTokenKind,
    unicodeOpTokenKind,
    prevTokenAllowsTightPrefix,
    prevTokenAllowsRecordDot,
    tokenEndsWithHash,
  )
where

import GHC.Parser.Aihc.Lex
import GHC.Parser.Aihc.Lex.Numbers (maxFloatExponent)
import GHC.Parser.Aihc.Lex.Pragmas (opensModuleBlock, parseControlPragma, parsePragmaType)
import GHC.Parser.Aihc.Syntax (Extension)
import Data.Text (Text)

-- | The tokens of the lexer before the layout algorithm runs.
scanRawTokens :: FilePath -> [Extension] -> Text -> [LexToken]
scanRawTokens sourceName exts input =
  scanAllTokens lexerEnv lexerState
  where
    (lexerEnv, lexerState) = mkInitialLexerState sourceName exts input

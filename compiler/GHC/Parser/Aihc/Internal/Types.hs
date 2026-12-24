{-# LANGUAGE GHC2021, ImplicitPrelude #-}

-- | The part of aihc-parser's @Aihc.Parser.Internal.Types@ that the flat
-- parser needs. The original module also exports the megaparsec stream.
module GHC.Parser.Aihc.Internal.Types
  ( ExtensionSet (..),
    SourceSpan (PackedSourceSpan),
    LexToken (..),
    LexTokenKind (..),
    TokenOrigin (..),
    ParserConfig (..),
  )
where

import GHC.Parser.Aihc (ParserConfig (..))
import GHC.Parser.Aihc.Lex.Types (LexToken (..), LexTokenKind (..), TokenOrigin (..))
import GHC.Parser.Aihc.Syntax.Core (ExtensionSet (..), SourceSpan (PackedSourceSpan))

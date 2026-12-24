{-# LANGUAGE GHC2021, ImplicitPrelude #-}
-- Vendored from aihc-parser 1d4e4eedbd7a8838efe2141a592fd91cc0e3eb54 (src-flat/Aihc/Parser/Internal/Flat/Common.hs) by utils/vendor-aihc-parser.sh.
-- Do not edit: change aihc-parser and run the script again.
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : GHC.Parser.Aihc.Internal.Flat.Common
-- Description : Shared helpers of the flat parser
--
-- Copies of pure helpers from "GHC.Parser.Aihc.Internal.Common". This library
-- can import only the exposed modules of the main library.
module GHC.Parser.Aihc.Internal.Flat.Common
  ( identifierName,
    withIdentifierName,
    mkNameAt,
    mkUnqualifiedNameAt,
    nameToUnqualified,
    foldInfixR,
    parens,
    sepBy1,
    sepEndBy,
    recordFieldNameParser,
    recordFieldsWithWildcardsParser,
    operatorNameParser,
    stringTextParser,
    identifierUnqualifiedNameParserC,
    hiddenPragma,
    warningPragmaParser,
    warningPragma,
    pragmaDeclParser,
    pragmaWithSpanParser,
    fixityDeclParser,
    fixityDeclPartsParser,
    varIdTok,
    thAnyEnabled,
  )
where

import GHC.Parser.Aihc.Internal.Flat.Monad
import GHC.Parser.Aihc.Internal.Flat.Tokens (Token, lexTokenKind, lexTokenSpan)
import GHC.Parser.Aihc.Internal.Testing (LexTokenKind (..))
import GHC.Parser.Aihc.Syntax
import Data.Text (Text)

-- | 'GHC.Parser.Aihc.Internal.Common.identifierName'.
identifierName :: Token -> Maybe Name
identifierName tok =
  case lexTokenKind tok of
    TkVarId ident -> Just $! mkNameAt tok Nothing NameVarId ident
    TkConId ident -> Just $! mkNameAt tok Nothing NameConId ident
    TkQVarId modName ident -> Just $! mkNameAt tok (Just modName) NameVarId ident
    TkQConId modName ident -> Just $! mkNameAt tok (Just modName) NameConId ident
    _ -> Nothing

-- | The same as 'identifierName', but with continuations: one for a token
-- that is not an identifier, and one for the name. Thus there is no 'Maybe'
-- value on the heap. Use this function in the frequent parsers.
withIdentifierName :: Token -> P a -> (Name -> P a) -> P a
withIdentifierName tok notIdentifier found =
  case lexTokenKind tok of
    TkVarId ident -> found $! mkNameAt tok Nothing NameVarId ident
    TkConId ident -> found $! mkNameAt tok Nothing NameConId ident
    TkQVarId modName ident -> found $! mkNameAt tok (Just modName) NameVarId ident
    TkQConId modName ident -> found $! mkNameAt tok (Just modName) NameConId ident
    _ -> notIdentifier
{-# INLINE withIdentifierName #-}

mkNameAt :: Token -> Maybe Text -> NameType -> Text -> Name
mkNameAt tok qualifier ty txt = Name qualifier ty txt $! lexTokenSpan tok

mkUnqualifiedNameAt :: Token -> NameType -> Text -> UnqualifiedName
mkUnqualifiedNameAt tok ty txt = UnqualifiedName ty txt $! lexTokenSpan tok

nameToUnqualified :: Name -> UnqualifiedName
nameToUnqualified name = UnqualifiedName (nameType name) (nameText name) (nameSourceSpan name)

foldInfixR :: (a -> (op, a) -> a) -> a -> [(op, a)] -> a
foldInfixR _ lhs [] = lhs
foldInfixR build lhs ((op, rhs) : rest) =
  build lhs (op, foldInfixR build rhs rest)

-- | 'GHC.Parser.Aihc.Internal.Common.parens'. See 'delimited' for the
-- layout rule in the parentheses.
parens :: P a -> P a
parens parser = expectedTok TkSpecialLParen *> delimited (parser <* expectedTok TkSpecialRParen)
{-# INLINE parens #-}

-- | 'Text.Megaparsec.sepBy1'.
sepBy1 :: P a -> P sep -> P [a]
sepBy1 p sep = (:) <$> p <*> many (sep *> p)
{-# INLINE sepBy1 #-}

-- | 'GHC.Parser.Aihc.Internal.Common.sepEndByDiscard'.
sepEndBy :: P a -> P sep -> P [a]
sepEndBy p sep = go
  where
    go = sepEndBy1 <|> pure []
    sepEndBy1 = do
      x <- p
      rest <- (sep *> go) <|> pure []
      pure (x : rest)
{-# INLINE sepEndBy #-}

-- | 'GHC.Parser.Aihc.Internal.Common.recordFieldNameParser'.
recordFieldNameParser :: P Name
recordFieldNameParser =
  label "field name" $
    tokenSatisfy identifierName <||> parens operatorNameParser

-- | 'GHC.Parser.Aihc.Internal.Common.operatorNameParser'.
operatorNameParser :: P Name
operatorNameParser =
  label "operator" $ tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkVarSym op -> Just $! mkNameAt tok Nothing NameVarSym op
      TkConSym op -> Just $! mkNameAt tok Nothing NameConSym op
      TkQVarSym modName op -> Just $! mkNameAt tok (Just modName) NameVarSym op
      TkQConSym modName op -> Just $! mkNameAt tok (Just modName) NameConSym op
      TkReservedAt -> Just $! mkNameAt tok Nothing NameVarSym "@"
      _ -> Nothing

-- | 'GHC.Parser.Aihc.Internal.Common.recordFieldsWithWildcardsParser'. The
-- 'Bool' is 'True' if the fields end with @..@.
recordFieldsWithWildcardsParser :: P [a] -> P ([a], Bool)
recordFieldsWithWildcardsParser fieldsParser = do
  rwcEnabled <- isExtensionEnabled RecordWildCards
  fields <- fieldsParser
  if rwcEnabled
    then do
      hasDotDot <- optionalTok TkReservedDotDot
      if hasDotDot
        then do
          _ <- optionalTok TkSpecialComma
          pure (fields, True)
        else pure (fields, False)
    else pure (fields, False)

-- | 'GHC.Parser.Aihc.Internal.Common.stringTextParser'.
stringTextParser :: P Text
stringTextParser =
  label "string literal" $ tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkString txt -> Just txt
      _ -> Nothing

-- | 'GHC.Parser.Aihc.Internal.Common.identifierUnqualifiedNameParser'.
identifierUnqualifiedNameParserC :: P UnqualifiedName
identifierUnqualifiedNameParserC =
  label "name" $ tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkVarId ident -> Just $! mkUnqualifiedNameAt tok NameVarId ident
      TkConId ident -> Just $! mkUnqualifiedNameAt tok NameConId ident
      _ -> Nothing

-- | 'GHC.Parser.Aihc.Internal.Common.varIdTok'.
varIdTok :: Text -> P ()
varIdTok expected =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkVarId ident | ident == expected -> Just ()
      _ -> Nothing

-- | 'GHC.Parser.Aihc.Internal.Common.hiddenPragma': take a pending pragma that
-- the function accepts, or fail.
hiddenPragma :: (Pragma -> Maybe a) -> P a
hiddenPragma f = takePragma f >>= maybe failHere pure

-- | 'GHC.Parser.Aihc.Internal.Import.warningPragmaParser'.
warningPragmaParser :: P Pragma
warningPragmaParser = hiddenPragma warningPragma

warningPragma :: Pragma -> Maybe Pragma
warningPragma p =
  case pragmaType p of
    PragmaWarning _ -> Just p
    PragmaDeprecated _ -> Just p
    _ -> Nothing

-- | 'GHC.Parser.Aihc.Internal.Common.pragmaWithSpanParser': take the first
-- pending pragma, with the span of its token.
pragmaWithSpanParser :: P (SourceSpan, Pragma)
pragmaWithSpanParser = takePragmaWithSpan Just >>= maybe failHere pure

-- | 'GHC.Parser.Aihc.Internal.Decl.pragmaDeclParser'.
pragmaDeclParser :: P Decl
pragmaDeclParser = do
  (pragmaSpan, pragma) <- pragmaWithSpanParser
  pure (DeclSourceSpan pragmaSpan (DeclPragma pragma))

-- | 'GHC.Parser.Aihc.Internal.Decl.fixityDeclParser'.
fixityDeclParser :: P Decl
fixityDeclParser = withSpanAnn DeclSourceSpan $ do
  (parsedAssoc, prec, mNamespace, ops) <- fixityDeclPartsParser
  pure (DeclFixity parsedAssoc mNamespace prec ops)

-- | 'GHC.Parser.Aihc.Internal.Decl.fixityDeclPartsParser'.
fixityDeclPartsParser :: P (FixityAssoc, Maybe Int, Maybe IEEntityNamespace, [UnqualifiedName])
fixityDeclPartsParser = do
  assoc <-
    (Infix <$ expectedTok TkKeywordInfix)
      <|> (InfixL <$ expectedTok TkKeywordInfixl)
      <|> (InfixR <$ expectedTok TkKeywordInfixr)
  prec <- optional precedence
  mNamespace <-
    optional
      ( (IEEntityNamespaceType <$ expectedTok TkKeywordType)
          <|> (IEEntityNamespaceData <$ expectedTok TkKeywordData)
      )
  ops <- fixityOperatorParser `sepBy1` expectedTok TkSpecialComma
  pure (assoc, prec, mNamespace, ops)
  where
    precedence =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkInteger n _
            | n <= 9 -> Just (fromInteger n)
          _ -> Nothing
    fixityOperatorParser = label "operator" (symbolic <|> backtick)
    symbolic =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkVarSym op -> Just $! mkUnqualifiedNameAt tok NameVarSym op
          TkConSym op -> Just $! mkUnqualifiedNameAt tok NameConSym op
          TkReservedColon -> Just $! mkUnqualifiedNameAt tok NameConSym ":"
          TkReservedRightArrow -> Just $! mkUnqualifiedNameAt tok NameVarSym "->"
          _ -> Nothing
    backtick = do
      expectedTok TkSpecialBacktick
      op <- identifierUnqualifiedNameParserC
      expectedTok TkSpecialBacktick
      pure op

-- | 'GHC.Parser.Aihc.Internal.Common.thAnyEnabled'.
thAnyEnabled :: P Bool
thAnyEnabled = do
  thEnabled <- isExtensionEnabled TemplateHaskellQuotes
  thFullEnabled <- isExtensionEnabled TemplateHaskell
  pure (thEnabled || thFullEnabled)

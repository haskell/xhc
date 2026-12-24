{-# LANGUAGE GHC2021, ImplicitPrelude #-}
-- Vendored from aihc-parser 1d4e4eedbd7a8838efe2141a592fd91cc0e3eb54 (src-flat/Aihc/Parser/Internal/Flat/Common.hs) by utils/vendor-aihc-parser.sh,
-- and patched for xhc to build GHC's syntax tree (see "GHC.Parser.Aihc.Build").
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
    tokenSpan,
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
    pragmaWithSpanParser,
    pragmaDeclParser,
    pragmaDecl,
    fixityDeclParser,
    fixityDeclPartsParser,
    fixitySig,
    varIdTok,
    thAnyEnabled,
  )
where

import Data.Text (Text)
import GHC.Builtin.WiredIn.Types (unrestrictedFunTyConName)
import GHC.Hs
import GHC.LanguageExtensions qualified as LangExt
import GHC.Parser.Aihc.Build
import GHC.Parser.Aihc.Internal.Flat.Monad
import GHC.Parser.Aihc.Internal.Flat.Tokens (Token, lexTokenKind, lexTokenSrcSpan)
import GHC.Parser.Aihc.Internal.Testing (LexTokenKind (..))
import GHC.Parser.Aihc.Syntax (Extension (..), IEEntityNamespace (..), Pragma (..), PragmaType (..))
import GHC.Parser.PostProcess (mkInlinePragma, mkOpaquePragma)
import GHC.Types.Name.Reader (getRdrName)
import GHC.Types.SourceText (SourceText (..))
import GHC.Types.SrcLoc (SrcSpan)
import Language.Haskell.Syntax.Basic qualified as Hs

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
mkNameAt tok qualifier ty txt = Name qualifier ty txt $! lexTokenSrcSpan tok

mkUnqualifiedNameAt :: Token -> NameType -> Text -> UnqualifiedName
mkUnqualifiedNameAt tok ty txt = UnqualifiedName ty txt $! lexTokenSrcSpan tok

-- | The span of a token.
tokenSpan :: Token -> SrcSpan
tokenSpan = lexTokenSrcSpan
{-# INLINE tokenSpan #-}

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
pragmaWithSpanParser :: P (SrcSpan, Pragma)
pragmaWithSpanParser = takePragmaWithSpan Just >>= maybe failHere pure

-- | 'GHC.Parser.Aihc.Internal.Common.pragmaDeclParser': a pragma in a list of
-- declarations. GHC's lexer makes a pragma that it does not know a comment;
-- it reads an inlining pragma as a signature (see @sigdecl@ in
-- "GHC.Parser"). Any other pragma is unsupported syntax.
pragmaDeclParser :: P PDecl
pragmaDeclParser = pragmaWithSpanParser >>= uncurry pragmaDecl

-- | A pragma in a list of declarations, at its span. See 'pragmaDeclParser'.
pragmaDecl :: SrcSpan -> Pragma -> P PDecl
pragmaDecl pragmaSpan pragma =
  case ghcPragma (pragmaRawText pragma) of
    Nothing -> pure PDeclDropped
    Just (keyword, rest)
      | Just spec <- lookup keyword inlineKeywords ->
          case pragmaActivation rest of
            Nothing -> unsupported "inline pragma activation"
            Just (activation, target) ->
              inlineSig pragmaSpan True target (mkInlinePragma NoSourceText spec activation)
      | keyword == "opaque" -> inlineSig pragmaSpan False rest (mkOpaquePragma NoSourceText)
      | otherwise -> unsupported "pragma"
  where
    inlineSig sp allowCon target prag = do
      magicHash <- ghcExtensionOn LangExt.MagicHash
      case pragmaTarget magicHash allowCon target of
        Just name -> pure (PDecl (atSpan sp (SigD noExtField (InlineSig noAnn name prag))))
        Nothing -> unsupported "inline pragma target"

-- | 'GHC.Parser.Aihc.Internal.Decl.fixityDeclParser'.
fixityDeclParser :: P (LSig GhcPs)
fixityDeclParser = withSpanAnn atSpan $ do
  (parsedAssoc, prec, mNamespace, ops) <- fixityDeclPartsParser
  pure (FixSig noAnn (fixitySig parsedAssoc mNamespace prec ops))

-- | A fixity signature. GHC's parser reads the operators in their term-level
-- name spaces, whatever the namespace keyword, and @->@ as the exact name of
-- the function type constructor (see @op@ in "GHC.Parser"). The parser reads
-- no @pattern@ namespace here.
fixitySig :: Hs.FixityDirection -> Maybe IEEntityNamespace -> Maybe Int -> [OperatorName] -> FixitySig GhcPs
fixitySig direction namespace prec ops =
  FixitySig noExtField namespaceSpec (map fixityOp ops) (Hs.Fixity (maybe 9 fromIntegral prec) direction)
  where
    fixityOp op
      | unqualifiedNameType op == NameVarSym,
        unqualifiedNameText op == "->" =
          atSpan (unqualifiedNameSourceSpan op) (getRdrName unrestrictedFunTyConName)
      | otherwise = lUName op
    namespaceSpec =
      case namespace of
        Just IEEntityNamespaceType -> TypeNamespaceSpecifier noAnn
        Just IEEntityNamespaceData -> DataNamespaceSpecifier noAnn
        _ -> NoNamespaceSpecifier noExtField

-- | 'GHC.Parser.Aihc.Internal.Decl.fixityDeclPartsParser'.
fixityDeclPartsParser :: P (Hs.FixityDirection, Maybe Int, Maybe IEEntityNamespace, [UnqualifiedName])
fixityDeclPartsParser = do
  assoc <-
    (Hs.InfixN <$ expectedTok TkKeywordInfix)
      <|> (Hs.InfixL <$ expectedTok TkKeywordInfixl)
      <|> (Hs.InfixR <$ expectedTok TkKeywordInfixr)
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

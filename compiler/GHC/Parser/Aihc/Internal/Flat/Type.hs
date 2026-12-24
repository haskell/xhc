{-# LANGUAGE GHC2021, ImplicitPrelude #-}
-- Vendored from aihc-parser 1d4e4eedbd7a8838efe2141a592fd91cc0e3eb54 (src-flat/Aihc/Parser/Internal/Flat/Type.hs) by utils/vendor-aihc-parser.sh,
-- and patched for xhc to build GHC's syntax tree (see "GHC.Parser.Aihc.Build").
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : GHC.Parser.Aihc.Internal.Flat.Type
-- Description : Types for the flat parser
--
-- This module is a port of "GHC.Parser.Aihc.Internal.Type" and of the context
-- parsers of "GHC.Parser.Aihc.Internal.Common". Each parser has the name of
-- the megaparsec parser that it copies. xhc's copy builds GHC's types.
--
-- The megaparsec parser has two parser families: one for types and one for
-- type signatures. The two families differ only in the context parser, thus
-- this module has one infix parser and one application parser.
module GHC.Parser.Aihc.Internal.Flat.Type
  ( typeParser,
    typeSignatureParser,
    typeAtomParser,
    typeAppParser,
    typeInfixParser,
    arrowKindParser,
    forallTelescopeParser,
    ContextMode (..),
    contextItemsParserWith,
    typeInfixOperatorParser,
    infixType,
    tyVarNameParser,
    isWildcardType,
  )
where

import Data.Char (isLower)
import Data.Maybe (maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Builtin.WiredIn.Types (consDataCon, tupleDataCon, unrestrictedFunTyConName)
import GHC.Hs hiding (UnicodeSyntax)
import GHC.LanguageExtensions qualified as LangExt
import GHC.Parser.Aihc.Build
import GHC.Parser.Aihc.Internal.Flat.Common
import {-# SOURCE #-} GHC.Parser.Aihc.Internal.Flat.Expr (exprParser)
import GHC.Parser.Aihc.Internal.Flat.Monad
import GHC.Parser.Aihc.Internal.Flat.Tokens (Token, lexTokenKind)
import GHC.Parser.Aihc.Internal.Testing (LexTokenKind (..))
import GHC.Parser.Aihc.Syntax (Extension (..))
import GHC.Types.Name.Occurrence (tvName)
import GHC.Types.Name.Reader (getRdrName)
import GHC.Types.SourceText (SourceText (..))
import GHC.Types.SrcLoc (GenLocated (..), unLoc)

type LType = LHsType GhcPs

-- | 'GHC.Parser.Aihc.Internal.Type.typeParser'.
typeParser :: P LType
typeParser =
  forallTypeParser <||> contextOrKindSigTypeParser

-- | 'GHC.Parser.Aihc.Internal.Type.typeSignatureParser'.
typeSignatureParser :: P LType
typeSignatureParser =
  forallSignatureTypeParser <||> contextOrFunSignatureTypeParser

-- | 'GHC.Parser.Aihc.Internal.Type.kindSigTypeParser'.
kindSigTypeParser :: P LType
kindSigTypeParser = do
  base <- typeFunParser
  mKind <- optionalTokThen TkReservedDoubleColon typeSignatureParser
  pure $ case mKind of
    Nothing -> base
    Just kind -> joinSpans base kind (HsKindSig noAnn base kind)

-- | 'GHC.Parser.Aihc.Internal.Type.forallSignatureTypeParser'.
forallSignatureTypeParser :: P LType
forallSignatureTypeParser = withSpanAnn atSpan $ do
  telescope <- forallTelescopeParser
  attachForallBody telescope <$> typeSignatureParser

-- | 'GHC.Parser.Aihc.Internal.Type.contextOrFunSignatureTypeParser'.
contextOrFunSignatureTypeParser :: P LType
contextOrFunSignatureTypeParser = do
  isContextType <- startsWithContextType
  if isContextType then contextSignatureTypeParser else typeFunParser

-- | 'GHC.Parser.Aihc.Internal.Type.contextSignatureTypeParser'.
contextSignatureTypeParser :: P LType
contextSignatureTypeParser = withSpanAnn atSpan $ do
  constraints <- contextItemsParserWith ContextSignature
  expectedTok TkReservedDoubleArrow
  HsQualTy noExtField (hsContext constraints) <$> typeSignatureParser

-- | 'GHC.Parser.Aihc.Internal.Type.contextOrKindSigTypeParser'.
contextOrKindSigTypeParser :: P LType
contextOrKindSigTypeParser = do
  isContextType <- startsWithContextType
  if isContextType then contextTypeParser else kindSigTypeParser

-- | 'GHC.Parser.Aihc.Internal.Type.forallTypeParser'.
forallTypeParser :: P LType
forallTypeParser = withSpanAnn atSpan $ do
  telescope <- forallTelescopeParser
  attachForallBody telescope <$> typeParser

-- | A @forall@ around a type. A kind signature at the end is a signature of
-- the whole quantified type.
attachForallBody :: Telescope -> LType -> HsType GhcPs
attachForallBody telescope body =
  case body of
    L l (HsKindSig x ty kind) -> HsKindSig x (L l (HsForAllTy noExtField (forallTele telescope) ty)) kind
    _ -> HsForAllTy noExtField (forallTele telescope) body

-- | 'GHC.Parser.Aihc.Internal.Type.forallTelescopeParser'.
forallTelescopeParser :: P Telescope
forallTelescopeParser = do
  expectedTok TkKeywordForall
  binders <- some forallBinderParser
  visible <-
    (False <$ expectedTok (TkVarSym "."))
      <|> (True <$ expectedTok TkReservedRightArrow)
  pure (Telescope visible binders)

-- | 'GHC.Parser.Aihc.Internal.Type.forallBinderParser'.
forallBinderParser :: P TyVarBinder
forallBinderParser =
  label "type variable" $
    withSpan $
      inferredBinder <||> specifiedKindedBinder <||> plainBinder
  where
    inferredBinder = do
      expectedTok TkSpecialLBrace
      braced $ do
        ident <- tyVarNameParser
        mKind <- optionalTokThen TkReservedDoubleColon typeParser
        expectedTok TkSpecialRBrace
        pure (\span' -> TyVarBinder span' ident mKind True False)
    specifiedKindedBinder = do
      expectedTok TkSpecialLParen
      delimited $ do
        ident <- tyVarNameParser
        expectedTok TkReservedDoubleColon
        kind <- typeParser
        expectedTok TkSpecialRParen
        pure (\span' -> TyVarBinder span' ident (Just kind) False False)
    plainBinder = do
      ident <- tyVarNameParser
      pure (\span' -> TyVarBinder span' ident Nothing False False)

-- | 'GHC.Parser.Aihc.Internal.Common.tyVarNameParser'.
tyVarNameParser :: P Text
tyVarNameParser =
  label "type variable" $ tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkVarId ident -> Just ident
      TkQVarId modName ident -> Just (modName <> "." <> ident)
      TkKeywordUnderscore -> Just "_"
      _ -> Nothing

-- | 'GHC.Parser.Aihc.Internal.Type.contextTypeParser'. A kind signature at the
-- end is a signature of the whole qualified type.
contextTypeParser :: P LType
contextTypeParser = withSpanAnn atSpan $ do
  constraints <- contextItemsParserWith ContextPlain
  expectedTok TkReservedDoubleArrow
  rhs <- typeParser
  pure $
    case rhs of
      L l (HsKindSig x ty kind) -> HsKindSig x (L l (HsQualTy noExtField (hsContext constraints) ty)) kind
      _ -> HsQualTy noExtField (hsContext constraints) rhs

-- | 'GHC.Parser.Aihc.Internal.Type.typeFunParser'. It is also
-- 'GHC.Parser.Aihc.Internal.Type.typeFunSignatureParser': the two parsers are
-- the same.
typeFunParser :: P LType
typeFunParser = do
  lhs <- typeInfixParser
  mArrow <- optional arrowKindParser
  case mArrow of
    Nothing -> pure lhs
    Just arrowKind -> do
      rhs <- typeSignatureParser
      pure (joinSpans lhs rhs (HsFunTy noExtField (multAnn arrowKind) lhs rhs))

-- | 'GHC.Parser.Aihc.Internal.Type.arrowKindParser'.
arrowKindParser :: P ArrowKind
arrowKindParser = do
  linearEnabled <- isExtensionEnabled LinearTypes
  (ArrowUnrestricted <$ expectedTok TkReservedRightArrow)
    <|> (if linearEnabled then linearArrowKindParser else failHere)

linearArrowKindParser :: P ArrowKind
linearArrowKindParser =
  (ArrowLinear <$ expectedTok TkLinearArrow)
    <|> try multiplicityAnnotatedArrowParser

-- | 'GHC.Parser.Aihc.Internal.Type.multiplicityAnnotatedArrowParser'.
multiplicityAnnotatedArrowParser :: P ArrowKind
multiplicityAnnotatedArrowParser = do
  expectedTok TkPrefixPercent
  mult <- typeAtomParser
  expectedTok TkReservedRightArrow
  pure $
    case unLoc mult of
      HsTyLit _ (HsNatural _ (IL _ _ 1)) -> ArrowLinear
      _ -> ArrowExplicit mult

-- | 'GHC.Parser.Aihc.Internal.Type.typeInfixParser'. It is also
-- 'GHC.Parser.Aihc.Internal.Type.typeSignatureInfixParser'.
typeInfixParser :: P LType
typeInfixParser = do
  lhs <- typeAppParser
  rest <- many ((,) <$> typeInfixOperatorParser <*> (typeAppParser >>= rejectBareTypeImplicitParam))
  pure (foldInfixR infixType lhs rest)

-- | An infix type. GHC's parser makes the operator an 'HsTyVar' at the span
-- of its name (see @tyop@ in "GHC.Parser").
infixType :: LType -> ((Name, PromotionFlag), LType) -> LType
infixType lhs ((op, promotion), rhs) =
  joinSpans lhs rhs (HsOpTy noExtField lhs operator rhs)
  where
    operator = atSpan (nameSourceSpan op) (HsTyVar noAnn promotion (lTypeName promotion op))

-- | 'GHC.Parser.Aihc.Internal.Type.typeInfixOperatorParser'.
typeInfixOperatorParser :: P (Name, PromotionFlag)
typeInfixOperatorParser =
  try promotedInfixOperatorParser
    <|> try backtickTypeOperatorParser
    <|> unpromotedInfixOperatorParser
  where
    unpromotedInfixOperatorParser =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkReservedColon -> Just (mkNameAt tok Nothing NameConSym ":", NotPromoted)
          TkVarSym op
            | op /= "." && op /= "!" && op /= "'" ->
                Just (mkNameAt tok Nothing NameVarSym op, NotPromoted)
          TkConSym op -> Just (mkNameAt tok Nothing NameConSym op, NotPromoted)
          TkQVarSym modName op -> Just (mkNameAt tok (Just modName) NameVarSym op, NotPromoted)
          TkQConSym modName op -> Just (mkNameAt tok (Just modName) NameConSym op, NotPromoted)
          _ -> Nothing

    backtickTypeOperatorParser = do
      expectedTok TkSpecialBacktick
      op <- tokenSatisfy identifierName
      expectedTok TkSpecialBacktick
      pure (op, NotPromoted)

    promotedInfixOperatorParser = do
      expectedTok (TkVarSym "'") <|> expectedTok TkTHQuoteTick
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkReservedColon -> Just (mkNameAt tok Nothing NameConSym ":", IsPromoted)
          TkVarSym sym
            | sym /= "." && sym /= "!" ->
                Just (mkNameAt tok Nothing NameVarSym sym, IsPromoted)
          TkConSym sym -> Just (mkNameAt tok Nothing NameConSym sym, IsPromoted)
          TkQVarSym modQual sym -> Just (mkNameAt tok (Just modQual) NameVarSym sym, IsPromoted)
          TkQConSym modQual sym -> Just (mkNameAt tok (Just modQual) NameConSym sym, IsPromoted)
          _ -> Nothing

-- | 'GHC.Parser.Aihc.Internal.Type.typeAppParser'. It is also
-- 'GHC.Parser.Aihc.Internal.Type.typeSignatureAppParser'.
typeAppParser :: P LType
typeAppParser = do
  first <- typeAtomParser
  rest <- many typeAppArgParser
  pure (foldl applyTypeAppArg first rest)

-- | The parser peeks at the token one time. A type application token
-- cannot start a type atom, thus the parser does not try the atom parser
-- after a failed type application.
typeAppArgParser :: P (Either LType LType)
typeAppArgParser = do
  tok <- peekTokenOf "type"
  case lexTokenKind tok of
    TkTypeApp -> Left <$> try invisibleTypeAppParser
    _ -> Right <$> (typeAtomParserWithToken tok >>= rejectBareTypeImplicitParam)

invisibleTypeAppParser :: P LType
invisibleTypeAppParser = do
  expectedTok TkTypeApp
  typeAtomParser >>= rejectBareTypeImplicitParam

-- | An argument of a type application. GHC keeps the parentheses of @*@ as an
-- invisible argument: @f \@*@ has the argument @(*)@, while @*@ elsewhere is
-- an 'HsStarTy' under StarIsType.
applyTypeAppArg :: LType -> Either LType LType -> LType
applyTypeAppArg fn (Left ty) = joinSpans fn ty (HsAppKindTy noAnn fn kindArg)
  where
    kindArg =
      case ty of
        L l HsStarTy {} -> L l (HsParTy parAnn ty)
        _ -> ty
applyTypeAppArg fn (Right ty) = joinSpans fn ty (HsAppTy noExtField fn ty)

-- | 'GHC.Parser.Aihc.Internal.Type.rejectBareTypeImplicitParam'.
rejectBareTypeImplicitParam :: LType -> P LType
rejectBareTypeImplicitParam ty =
  case unLoc ty of
    HsIParamTy {} -> failHere
    _ -> pure ty

isWildcardType :: LType -> Bool
isWildcardType ty =
  case unLoc ty of
    HsWildCardTy {} -> True
    _ -> False

-- | 'GHC.Parser.Aihc.Internal.Type.typeAtomParserByToken'.
--
-- 'GHC.Parser.Aihc.Internal.Type.typeAtomParserAlternatives' can accept no
-- implicit parameter token. Thus this parser fails for such a token if the
-- extension is off.
typeAtomParser :: P LType
typeAtomParser = peekTokenOf "type" >>= typeAtomParserWithToken

-- | 'typeAtomParser' for a token that the caller peeked at.
typeAtomParserWithToken :: Token -> P LType
typeAtomParserWithToken = typeAtomWith NotPromoted
{-# INLINE typeAtomParserWithToken #-}

-- | A type atom, which is promoted with 'IsPromoted': the atom after the
-- quote of 'promotedTypeParser'. aihc-parser parses the atom and then marks
-- it promoted; the atoms that cannot be promoted fail after they are parsed.
typeAtomWith :: PromotionFlag -> Token -> P LType
typeAtomWith promotion tok =
  case lexTokenKind tok of
    TkInteger n _ -> plain (spanned (HsTyLit noExtField (HsNatural noExtField (IL NoSourceText False n))))
    TkString str -> plain (spanned (HsTyLit noExtField (HsString NoSourceText (textHText str))))
    TkChar c -> plain (spanned (HsTyLit noExtField (HsChar NoSourceText c)))
    TkQuasiQuote quoter body -> plain (spanned (HsSpliceTy noExtField (quasiQuoteSplice quoter body)))
    TkTHSplice -> do
      thAny <- thAnyEnabled
      if thAny then plain thSpliceTypeParser else failExpecting "type"
    TkImplicitParam {} -> do
      ipEnabled <- isExtensionEnabled ImplicitParams
      if ipEnabled then plain typeImplicitParamParser else failExpecting "type"
    TkSpecialLBracket -> typeListParser promotion
    TkSpecialLParen -> try (typeParenOperatorParser promotion) <|> typeParenOrTupleParser promotion
    TkSpecialUnboxedLParen -> typeParenOrTupleParser promotion
    TkKeywordUnderscore -> plain (spanned wildcardTy)
    TkVarId {} -> typeIdentifierWithToken promotion tok
    TkConId {} -> typeIdentifierWithToken promotion tok
    TkQVarId {} -> typeIdentifierWithToken promotion tok
    TkQConId {} -> typeIdentifierWithToken promotion tok
    _ ->
      case promotion of
        NotPromoted -> try promotedTypeParser <||> typeStarParser <||> typeIdentifierWithToken promotion tok
        IsPromoted ->
          try promotedTypeParser
            <||> (typeStarParser *> failHere)
            <||> typeIdentifierWithToken promotion tok
  where
    spanned ty = let !r = atSpan (tokenSpan tok) ty in r <$ takePeeked tok
    plain = notPromotable promotion

-- | An atom that cannot be promoted fails after its tokens in a promoted
-- atom.
notPromotable :: PromotionFlag -> P a -> P a
notPromotable promotion parser =
  case promotion of
    NotPromoted -> parser
    IsPromoted -> parser <* failHere
{-# INLINE notPromotable #-}

-- | 'GHC.Parser.Aihc.Internal.Type.thSpliceTypeParser'.
thSpliceTypeParser :: P LType
thSpliceTypeParser = withSpanAnn atSpan $ do
  expectedTok TkTHSplice
  body <- parenSpliceBody <|> bareSpliceBody
  pure (HsSpliceTy noExtField (HsUntypedSpliceExpr noAnn body))
  where
    parenSpliceBody = withSpanAnn atSpan (HsPar parAnn <$> parens exprParser)
    bareSpliceBody =
      tokenSatisfy $ \tok ->
        case identifierName tok of
          Just name -> Just (atSpan (nameSourceSpan name) (HsVar noExtField (lName name)))
          Nothing -> Nothing

-- | 'GHC.Parser.Aihc.Internal.Type.typeImplicitParamParser'.
typeImplicitParamParser :: P LType
typeImplicitParamParser = withSpanAnn atSpan $ do
  name <- implicitParamNameParser
  expectedTok TkReservedDoubleColon
  HsIParamTy noAnn (lA (ipName name)) <$> typeSignatureParser

implicitParamNameParser :: P Text
implicitParamNameParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkImplicitParam name -> Just name
      _ -> Nothing

-- | 'GHC.Parser.Aihc.Internal.Type.promotedTypeParser'.
promotedTypeParser :: P LType
promotedTypeParser = withSpanAnn relocate $ do
  expectedTok (TkVarSym "'") <|> expectedTok TkTHQuoteTick
  peekTokenOf "type" >>= typeAtomWith IsPromoted

-- | 'GHC.Parser.Aihc.Internal.Type.typeParenOperatorParser'.
typeParenOperatorParser :: PromotionFlag -> P LType
typeParenOperatorParser promotion = withSpanAnn atSpan $ do
  expectedTok TkSpecialLParen
  starIsType <- isExtensionEnabled StarIsType
  unicodeSyntax <- isExtensionEnabled UnicodeSyntax
  op <- delimited $ do
    op <- tokenSatisfy $ \tok ->
      case lexTokenKind tok of
        TkVarSym sym | not (isStarTypeSymbol starIsType unicodeSyntax sym) -> Just $! mkNameAt tok Nothing NameVarSym sym
        TkConSym sym | not (isStarTypeSymbol starIsType unicodeSyntax sym) -> Just $! mkNameAt tok Nothing NameConSym sym
        TkQVarSym modQual sym -> Just $! mkNameAt tok (Just modQual) NameVarSym sym
        TkQConSym modQual sym -> Just $! mkNameAt tok (Just modQual) NameConSym sym
        TkReservedRightArrow -> Just $! mkNameAt tok Nothing NameVarSym "->"
        TkReservedColon -> Just $! mkNameAt tok Nothing NameConSym ":"
        _ -> Nothing
    expectedTok TkSpecialRParen
    pure op
  case (nameQualifier op, nameType op, nameText op) of
    (Nothing, NameVarSym, "->") ->
      notPromotable promotion (pure (HsTyVar noAnn NotPromoted (lA (getRdrName unrestrictedFunTyConName))))
    (Nothing, NameConSym, ":") -> pure (HsTyVar noAnn promotion (lA (getRdrName consDataCon)))
    _ -> pure (HsTyVar noAnn promotion (lTypeName promotion op))

typeIdentifierWithToken :: PromotionFlag -> Token -> P LType
typeIdentifierWithToken promotion tok =
  case lexTokenKind tok of
    TkVarId ident
      | Just (c, _) <- T.uncons ident,
        isLower c || c == '_' ->
          let !name = mkNameAt tok Nothing NameVarId ident
           in notPromotable promotion (spanned (nameSourceSpan name) (HsTyVar noAnn NotPromoted (lNameIn tvName name)))
    _ ->
      withIdentifierName tok (failExpecting "type") $ \name ->
        spanned (nameSourceSpan name) (HsTyVar noAnn promotion (lTypeName promotion name))
  where
    spanned nameSpan ty = let !r = atSpan nameSpan ty in r <$ takePeeked tok

typeStarParser :: P LType
typeStarParser = do
  starIsType <- isExtensionEnabled StarIsType
  unicodeSyntax <- isExtensionEnabled UnicodeSyntax
  if starIsType
    then tokenSatisfy $ \tok ->
      case lexTokenKind tok of
        TkVarSym sym | isStarTypeSymbol starIsType unicodeSyntax sym -> Just (atSpan (tokenSpan tok) (HsStarTy noAnn))
        TkConSym sym | isStarTypeSymbol starIsType unicodeSyntax sym -> Just (atSpan (tokenSpan tok) (HsStarTy noAnn))
        _ -> Nothing
    else failHere

isStarTypeSymbol :: Bool -> Bool -> Text -> Bool
isStarTypeSymbol starIsType unicodeSyntax sym =
  starIsType && (sym == "*" || (unicodeSyntax && sym == "★"))

-- | 'GHC.Parser.Aihc.Internal.Type.typeListParser'. GHC's parser reads @[]@
-- and @[t]@ depending on ListTuplePuns (see @atype@ in "GHC.Parser", and
-- 'GHC.Parser.PostProcess.mkListSyntaxTy0' and
-- 'GHC.Parser.PostProcess.mkListSyntaxTy1').
typeListParser :: PromotionFlag -> P LType
typeListParser promotion = withSpanAnn atSpan $ do
  expectedTok TkSpecialLBracket
  delimited $ do
    closedImmediately <- optionalTok TkSpecialRBracket
    if closedImmediately
      then case promotion of
        IsPromoted -> pure (HsExplicitListTy (noAnn, noAnn, noAnn) IsPromoted [])
        NotPromoted -> do
          puns <- ghcExtensionOn LangExt.ListTuplePuns
          pure $
            if puns
              then HsTyVar noAnn NotPromoted (lA listTyRdrName)
              else HsExplicitListTy (noAnn, noAnn, noAnn) NotPromoted []
      else do
        elems <- typeParser `sepBy1` expectedTok TkSpecialComma
        expectedTok TkSpecialRBracket
        case promotion of
          IsPromoted -> pure (HsExplicitListTy (noAnn, noAnn, noAnn) IsPromoted (map stripParTy elems))
          NotPromoted -> do
            puns <- ghcExtensionOn LangExt.ListTuplePuns
            pure $ case elems of
              [elemTy] | puns -> HsListTy noAnn elemTy
              _ -> HsExplicitListTy (noAnn, noAnn, noAnn) NotPromoted elems

-- | 'GHC.Parser.Aihc.Internal.Type.typeParenOrTupleParser'. GHC's parser reads
-- @(a, b)@ depending on ListTuplePuns (see
-- 'GHC.Parser.PostProcess.mkTupleSyntaxTy').
typeParenOrTupleParser :: PromotionFlag -> P LType
typeParenOrTupleParser promotion = withSpanAnn atSpan $ do
  (tupleBoxity, closeTok) <- tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkSpecialLParen -> Just (Boxed, TkSpecialRParen)
      TkSpecialUnboxedLParen -> Just (Unboxed, TkSpecialUnboxedRParen)
      _ -> Nothing
  delimited $ do
    closedImmediately <- optionalTok closeTok
    if closedImmediately
      then tupleType tupleBoxity []
      else try (tupleConstructorParser tupleBoxity closeTok) <|> parenthesizedTypeOrTupleParser tupleBoxity closeTok
  where
    tupleConstructorParser tupleBoxity closeTok = do
      expectedTok TkSpecialComma
      moreCommas <- many (expectedTok TkSpecialComma)
      expectedTok closeTok
      let arity = 2 + length moreCommas
      case promotion of
        IsPromoted -> pure (HsTyVar noAnn IsPromoted (lA (getRdrName (tupleDataCon tupleBoxity arity))))
        NotPromoted -> do
          puns <- ghcExtensionOn LangExt.ListTuplePuns
          pure (HsTyVar noAnn NotPromoted (lA (builtinTupleTyName puns tupleBoxity arity)))

    parenthesizedTypeOrTupleParser tupleBoxity closeTok = do
      first <- typeParser
      mKind <- if tupleBoxity == Boxed then optionalTokThen TkReservedDoubleColon typeParser else pure Nothing
      case mKind of
        Just kind -> do
          expectedTok closeTok
          notPromotable promotion (pure (HsParTy parAnn (joinSpans first kind (HsKindSig noAnn first kind))))
        Nothing -> do
          hasComma <- optionalTok TkSpecialComma
          if hasComma
            then do
              second <- typeParser
              more <- many (expectedTok TkSpecialComma *> typeParser)
              expectedTok closeTok
              tupleType tupleBoxity (first : second : more)
            else do
              hasPipe <- if tupleBoxity == Unboxed then optionalTok TkReservedPipe else pure False
              if hasPipe
                then do
                  rest <- typeParser `sepBy1` expectedTok TkReservedPipe
                  expectedTok closeTok
                  notPromotable promotion (pure (HsSumTy noAnn (first : rest)))
                else do
                  expectedTok closeTok
                  case tupleBoxity of
                    Boxed -> notPromotable promotion (pure (HsParTy parAnn first))
                    Unboxed -> tupleType Unboxed [first]

    tupleType tupleBoxity elems =
      case promotion of
        IsPromoted -> pure (HsExplicitTupleTy noAnn IsPromoted (map stripParTy elems))
        NotPromoted
          | tupleBoxity == Boxed -> do
              puns <- ghcExtensionOn LangExt.ListTuplePuns
              pure $
                if puns
                  then HsTupleTy noAnn HsBoxedOrConstraintTuple elems
                  else HsExplicitTupleTy noAnn NotPromoted elems
          | otherwise -> pure (HsTupleTy noAnn HsUnboxedTuple elems)

-------------------------------------------------------------------------------
-- Contexts

-- | 'GHC.Parser.Aihc.Internal.Common.startsWithContextType': a scan for @=>@ at
-- the bracket depth zero.
startsWithContextType :: P Bool
startsWithContextType = scanTokens go []
  where
    {-# INLINE go #-}
    go :: [LexTokenKind] -> LexTokenKind -> Bool -> Scan [LexTokenKind]
    go [] kind hidden
      | hidden = ScanDone False
      | otherwise =
          case kind of
            TkEOF -> ScanDone False
            TkReservedDoubleArrow -> ScanDone True
            TkReservedDoubleColon -> ScanDone False
            TkReservedRightArrow -> ScanDone False
            TkReservedEquals -> ScanDone False
            TkSpecialComma -> ScanDone False
            TkSpecialSemicolon -> ScanDone False
            TkReservedPipe -> ScanDone False
            TkSpecialRParen -> ScanDone False
            TkSpecialUnboxedRParen -> ScanDone False
            TkSpecialRBracket -> ScanDone False
            TkSpecialRBrace -> ScanDone False
            TkTHExpQuoteClose -> ScanDone False
            TkTHTypedQuoteClose -> ScanDone False
            TkKeywordThen -> ScanDone False
            TkKeywordElse -> ScanDone False
            TkKeywordOf -> ScanDone False
            TkKeywordIn -> ScanDone False
            TkKeywordInstance -> ScanDone False
            TkKeywordWhere -> ScanDone False
            TkKeywordDeriving -> ScanDone False
            TkKeywordClass -> ScanDone False
            TkKeywordData -> ScanDone False
            TkKeywordNewtype -> ScanDone False
            _ -> ScanNext (maybeToList (bracketCloser kind))
    go stack@(expectedClose : outer) kind _
      | kind == TkEOF = ScanDone False
      | kind == expectedClose = ScanNext outer
      | otherwise = ScanNext (maybe stack (: stack) (bracketCloser kind))

    bracketCloser kind =
      case kind of
        TkSpecialLParen -> Just TkSpecialRParen
        TkSpecialUnboxedLParen -> Just TkSpecialUnboxedRParen
        TkSpecialLBracket -> Just TkSpecialRBracket
        TkTHExpQuoteOpen -> Just TkTHExpQuoteClose
        TkTHTypedQuoteOpen -> Just TkTHTypedQuoteClose
        TkTHDeclQuoteOpen -> Just TkTHExpQuoteClose
        TkTHTypeQuoteOpen -> Just TkTHExpQuoteClose
        TkTHPatQuoteOpen -> Just TkTHExpQuoteClose
        TkSpecialLBrace -> Just TkSpecialRBrace
        _ -> Nothing

-- | The bracket depth change of a token in the scans of the context
-- parsers. They count only parentheses and brackets.
depthChange :: LexTokenKind -> Int
depthChange kind =
  case kind of
    TkSpecialLParen -> 1
    TkSpecialUnboxedLParen -> 1
    TkSpecialLBracket -> 1
    _ -> 0

isDepthCloser :: LexTokenKind -> Bool
isDepthCloser kind =
  case kind of
    TkSpecialRParen -> True
    TkSpecialUnboxedRParen -> True
    TkSpecialRBracket -> True
    _ -> False

-- | The parsers of a context: see 'contextItemsParserWith'.
data ContextMode
  = -- | The items of a type signature context: 'typeSignatureParser', and
    -- atoms that are not bare implicit parameters.
    ContextSignature
  | -- | The items of other contexts: 'typeParser' and 'typeAtomParser'.
    ContextPlain

-- | The parser of a whole context item.
contextItemTypeParser :: ContextMode -> P LType
contextItemTypeParser mode =
  case mode of
    ContextSignature -> typeSignatureParser
    ContextPlain -> typeParser
{-# INLINE contextItemTypeParser #-}

-- | The parser of an atom of a context item.
contextAtomParser :: ContextMode -> P LType
contextAtomParser mode =
  case mode of
    ContextSignature -> typeAtomParser >>= rejectBareTypeImplicitParam
    ContextPlain -> typeAtomParser
{-# INLINE contextAtomParser #-}

-- | 'GHC.Parser.Aihc.Internal.Common.contextItemsParserWith'.
--
-- The mode selects the item and atom parsers. A mode, not parser
-- arguments, keeps the calls of these parsers known calls. An unknown call
-- of a parser makes partial applications in the generic apply code of the
-- runtime.
contextItemsParserWith :: ContextMode -> P [LType]
contextItemsParserWith mode =
  try parenthesizedContextItemsParser <|> fmap pure (contextItemParserWith mode)
  where
    parenthesizedContextItemsParser = withSpanAnn annotateSingleItem $ do
      items <- parens (listContextItemParser `sepEndBy` expectedTok TkSpecialComma)
      guardNotFollowedBy constraintInfixOpStart
      case items of
        [] -> failHere
        _ -> pure items

    annotateSingleItem sp items =
      case items of
        [item] -> [atSpan sp (HsParTy parAnn item)]
        _ -> items

    listContextItemParser =
      try quantifiedContextItemParser <|> contextItemParserWith mode

    quantifiedContextItemParser = do
      starts <- startsQuantifiedConstraint
      guardP starts
      contextItemTypeParser mode

    constraintInfixOpStart kind =
      case kind of
        TkVarSym op -> op /= "." && op /= "!"
        TkConSym _ -> True
        TkQVarSym _ _ -> True
        TkQConSym _ _ -> True
        TkSpecialBacktick -> True
        _ -> False

-- | The scan of 'contextItemsParserWith' for a @forall@ or a @=>@ of the
-- list item.
startsQuantifiedConstraint :: P Bool
startsQuantifiedConstraint = scanTokens go (0 :: Int)
  where
    {-# INLINE go #-}
    go depth kind hidden
      | depth == 0 && hidden = ScanDone False
      | otherwise =
          case kind of
            TkEOF -> ScanDone False
            TkKeywordForall | depth == 0 -> ScanDone True
            TkReservedDoubleArrow | depth == 0 -> ScanDone True
            TkSpecialComma | depth == 0 -> ScanDone False
            TkSpecialSemicolon -> ScanDone False
            TkReservedEquals -> ScanDone False
            TkReservedPipe -> ScanDone False
            TkKeywordWhere -> ScanDone False
            _
              | isDepthCloser kind -> if depth > 0 then ScanNext (depth - 1) else ScanDone False
              | otherwise -> ScanNext (depth + depthChange kind)

-- | Fail if the next token satisfies the test. The layout rule can hide the
-- next token.
guardNotFollowedBy :: (LexTokenKind -> Bool) -> P ()
guardNotFollowedBy test = do
  next <- peekTokenKind
  guardP (not (maybe False test next))

-- | 'GHC.Parser.Aihc.Internal.Common.contextItemParserWith'.
contextItemParserWith :: ContextMode -> P LType
contextItemParserWith mode =
  withSpanAnn relocate $
    try parenthesizedContextItemParser <|> try kindSigContextItemParser <|> bareContextItemParser
  where
    bareContextItemParser =
      implicitParamItem
        <|> withSpanAnn atSpan (wildcardTy <$ expectedTok TkKeywordUnderscore)
        <|> constraintTypeParser

    implicitParamItem = withSpanAnn atSpan $ do
      name <- implicitParamNameParser
      expectedTok TkReservedDoubleColon
      HsIParamTy noAnn (lA (ipName name)) <$> contextItemTypeParser mode

    parenthesizedContextItemParser = withSpanAnn atSpan $ do
      item <- parens (contextItemParserWith mode)
      followed <- optional (try (lookAhead constraintTypeInfixOperatorParser))
      guardP (null followed)
      pure (HsParTy parAnn item)

    kindSigContextItemParser = withSpanAnn atSpan $ do
      found <- hasKindSignatureAtTopLevel
      guardP found
      ty <- constraintTypeAppParser
      expectedTok TkReservedDoubleColon
      HsKindSig noAnn ty <$> kindTypeParser

    constraintTypeParser = do
      first <- constraintTypeAppParser
      rest <- many ((,) <$> constraintTypeInfixOperatorParser <*> constraintTypeAppParser)
      pure (foldInfixR infixType first rest)

    constraintTypeAppParser = do
      first <- contextAtomParser mode
      rest <- many constraintTypeAppArgParser
      pure (foldl applyTypeAppArg first rest)

    constraintTypeAppArgParser =
      (Left <$> try (expectedTok TkTypeApp *> (contextAtomParser mode >>= rejectBareTypeImplicitParam)))
        <|> (Right <$> (contextAtomParser mode >>= rejectBareTypeImplicitParam))

    kindTypeParser = do
      first <- constraintTypeAppParser
      rest <- many ((,) <$> constraintTypeInfixOperatorParser <*> constraintTypeAppParser)
      let baseType = foldInfixR infixType first rest
      mRhs <- optionalTokThen TkReservedRightArrow kindTypeParser
      pure $ case mRhs of
        Nothing -> baseType
        Just rhs -> joinSpans baseType rhs (HsFunTy noExtField (multAnn ArrowUnrestricted) baseType rhs)

    constraintTypeInfixOperatorParser =
      try promotedConsParser <|> try backtickConstraintOperatorParser <|> unpromotedInfixOperatorParser

    backtickConstraintOperatorParser = do
      expectedTok TkSpecialBacktick
      op <- tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkVarId name -> Just $! mkNameAt tok Nothing NameVarId name
          TkConId name -> Just $! mkNameAt tok Nothing NameConId name
          _ -> Nothing
      expectedTok TkSpecialBacktick
      pure (op, NotPromoted)

    unpromotedInfixOperatorParser =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkVarSym op
            | op /= "." && op /= "!" ->
                Just (mkNameAt tok Nothing NameVarSym op, NotPromoted)
          TkConSym op -> Just (mkNameAt tok Nothing NameConSym op, NotPromoted)
          TkQVarSym modName op -> Just (mkNameAt tok (Just modName) NameVarSym op, NotPromoted)
          TkQConSym modName op -> Just (mkNameAt tok (Just modName) NameConSym op, NotPromoted)
          _ -> Nothing

    promotedConsParser =
      withSpanAnn (\span' () -> (Name Nothing NameConSym ":" span', IsPromoted)) $
        expectedTok (TkVarSym "'") *> expectedTok TkReservedColon

-- | The scan of 'contextItemParserWith' for a @::@ at the bracket depth
-- zero.
hasKindSignatureAtTopLevel :: P Bool
hasKindSignatureAtTopLevel = scanTokens go (0 :: Int)
  where
    {-# INLINE go #-}
    go depth kind hidden
      | depth == 0 && hidden = ScanDone False
      | otherwise =
          case kind of
            TkEOF -> ScanDone False
            TkReservedDoubleColon | depth == 0 -> ScanDone True
            TkReservedRightArrow | depth == 0 -> ScanDone False
            TkReservedDoubleArrow | depth == 0 -> ScanDone False
            TkSpecialComma | depth == 0 -> ScanDone False
            TkSpecialSemicolon -> ScanDone False
            TkReservedEquals -> ScanDone False
            TkReservedPipe -> ScanDone False
            TkReservedLeftArrow -> ScanDone False
            TkKeywordWhere -> ScanDone False
            TkKeywordDeriving -> ScanDone False
            TkKeywordInstance -> ScanDone False
            TkKeywordClass -> ScanDone False
            TkKeywordData -> ScanDone False
            TkKeywordNewtype -> ScanDone False
            TkKeywordType -> ScanDone False
            TkKeywordImport -> ScanDone False
            TkKeywordModule -> ScanDone False
            TkKeywordLet -> ScanDone False
            TkKeywordIn -> ScanDone False
            TkKeywordDo -> ScanDone False
            TkKeywordOf -> ScanDone False
            TkKeywordThen -> ScanDone False
            TkKeywordElse -> ScanDone False
            _
              | isDepthCloser kind -> if depth > 0 then ScanNext (depth - 1) else ScanDone False
              | otherwise -> ScanNext (depth + depthChange kind)

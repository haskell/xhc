{-# LANGUAGE GHC2021, ImplicitPrelude #-}
-- Vendored from aihc-parser 1d4e4eedbd7a8838efe2141a592fd91cc0e3eb54 (src-flat/Aihc/Parser/Internal/Flat/Decl.hs) by utils/vendor-aihc-parser.sh,
-- and patched for xhc to build GHC's syntax tree (see "GHC.Parser.Aihc.Build").
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : GHC.Parser.Aihc.Internal.Flat.Decl
-- Description : Declarations for the flat parser
--
-- This module is a port of "GHC.Parser.Aihc.Internal.Decl". Each parser has the
-- name of the megaparsec parser that it copies. xhc's copy builds GHC's
-- declarations.
module GHC.Parser.Aihc.Internal.Flat.Decl
  ( declParser,
  )
where

import Control.Applicative qualified as A
import Control.Monad (when)
import Data.Char (isLower)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Builtin.WiredIn.Types (nilDataCon, sumDataCon, tupleDataCon)
import GHC.Hs
import GHC.Parser.Aihc.Build
import GHC.Parser.Aihc.Internal.Flat.Common
import GHC.Parser.Aihc.Internal.Flat.Expr (equationRhsParser, exprParser, functionHeadParser, startsWithTypeSig, typedBindingOrSignatureParser, typedSignaturePrefixParser)
import GHC.Parser.Aihc.Internal.Flat.Monad
import GHC.Parser.Aihc.Internal.Flat.Pattern (apatParser, binderNameParser, lpatParser, operatorUnqualifiedNameParser, patternParser)
import GHC.Parser.Aihc.Internal.Flat.Tokens (lexTokenKind)
import GHC.Parser.Aihc.Internal.Flat.Type (ContextMode (..), arrowKindParser, contextItemsParserWith, forallTelescopeParser, infixType, typeAppParser, typeAtomParser, typeInfixOperatorParser, typeInfixParser, typeParser, typeSignatureParser)
import GHC.Parser.Aihc.Internal.Testing (LexTokenKind (..))
import GHC.Parser.Aihc.Syntax (Extension (..), Pragma (..), PragmaType (..), PragmaUnpackKind (..))
import GHC.Parser.Aihc.Syntax qualified as S
import GHC.Types.ForeignCall
import GHC.Types.InlinePragma (ActivationGhc, ActivationX (..))
import GHC.Types.Name.Occurrence (isTcClsNameSpace, mkOccNameFS, mkVarOccFS, occNameFS, occNameSpace, tcClsName)
import GHC.Types.Name.Reader (RdrName (..), getRdrName, isQual, isRdrTyVar, mkRdrUnqual, promoteRdrName)
import GHC.Types.SourceText (SourceText (..))
import GHC.Types.SrcLoc (GenLocated (..), SrcSpan, noLoc, noSrcSpan, unLoc)
import Language.Haskell.Syntax.Basic qualified as Hs
import Language.Haskell.Syntax.Decls.Overlap (OverlapMode (..))

type LType = LHsType GhcPs

-- | A declaration at its span.
declAt :: P (HsDecl GhcPs) -> P PDecl
declAt parser = withSpanAnn (\sp decl -> PDecl (atSpan sp decl)) parser
{-# INLINE declAt #-}

-- | 'GHC.Parser.Aihc.Internal.Decl.declParser'.
declParser :: P PDecl
declParser = do
  pending <- pendingPragmas
  case pending of
    [] -> ordinaryDeclParser
    _ -> pragmaDeclParser

-- | 'GHC.Parser.Aihc.Internal.Decl.ordinaryDeclParser'.
ordinaryDeclParser :: P PDecl
ordinaryDeclParser = do
  (tokKind, nextTokKind) <- lookAhead peekTwoTokenKinds
  let valueDecl = do
        exprFallback <- exprDeclEnabled
        if exprFallback
          then try valueDeclParser <|> exprDeclParser
          else valueDeclParser
      sigOrValueDecl = do
        typeSigPrefix <- startsWithTypeSig
        if typeSigPrefix
          then typeSigOrPatternTypeSigDeclParser
          else valueDecl
      fallbackDecl = do
        typeSigPrefix <- startsWithTypeSig
        exprFallback <- exprDeclEnabled
        (if typeSigPrefix then typeSigOrPatternTypeSigDeclParser else failHere)
          <|> try valueDeclParser
          <|> patternBindDeclParser
          <|> (if exprFallback then exprDeclParser else failHere)
  case tokKind of
    TkKeywordData
      | nextTokKind == TkVarId "family" -> region "while parsing data family declaration" dataFamilyDeclParser
      | nextTokKind == TkKeywordInstance -> region "while parsing data family instance" dataFamilyInstParser
      | otherwise -> region "while parsing data declaration" dataDeclParser
    TkKeywordClass -> region "while parsing class declaration" classDeclParser
    TkKeywordDefault -> defaultDeclParser
    TkKeywordDeriving -> region "while parsing deriving declaration" standaloneDerivingDeclParser
    TkKeywordForeign -> region "while parsing foreign declaration" foreignDeclParser
    TkKeywordInfix -> region "while parsing fixity declaration" fixityDecl
    TkKeywordInfixl -> region "while parsing fixity declaration" fixityDecl
    TkKeywordInfixr -> region "while parsing fixity declaration" fixityDecl
    TkKeywordInstance -> region "while parsing instance declaration" instanceDeclParser
    TkKeywordNewtype
      | nextTokKind == TkKeywordInstance -> region "while parsing newtype family instance" newtypeFamilyInstParser
      | otherwise -> region "while parsing newtype declaration" newtypeDeclParser
    TkKeywordType ->
      case nextTokKind of
        TkVarId "role" -> roleAnnotationDeclParser
        TkVarId "family" -> region "while parsing type family declaration" typeFamilyDeclParser
        TkKeywordData -> region "while parsing type data declaration" typeDataDeclParser
        TkKeywordInstance -> region "while parsing type family instance" typeFamilyInstParser
        _ -> region "while parsing type declaration" typeDeclarationParser
    TkKeywordPattern -> region "while parsing pattern synonym declaration" patternSynonymParser
    TkPragmaOpen "RULES" -> rulesDeclParser
    TkVarId {} ->
      case nextTokKind of
        TkReservedDoubleColon -> sigOrValueDecl
        TkSpecialComma -> sigOrValueDecl
        TkReservedEquals -> valueDecl
        TkVarSym "+" -> do
          nPlusK <- isExtensionEnabled NPlusKPatterns
          if nPlusK
            then nonBareVarPatternBindDeclParser <|> valueDecl
            else valueDecl
        _
          | patternBindMayFollowVarId nextTokKind ->
              nonBareVarPatternBindDeclParser <|> valueDecl
          | otherwise -> valueDecl
    _ -> fallbackDecl
  where
    fixityDecl = (\(L l sig) -> PDecl (L l (SigD noExtField sig))) <$> fixityDeclParser

patternBindMayFollowVarId :: LexTokenKind -> Bool
patternBindMayFollowVarId kind =
  case kind of
    TkReservedAt -> True
    TkConSym {} -> True
    TkQConSym {} -> True
    TkReservedColon -> True
    TkSpecialBacktick -> True
    _ -> False

-- | 'GHC.Parser.Aihc.Internal.Decl.nonBareVarPatternBindDeclParser'.
nonBareVarPatternBindDeclParser :: P PDecl
nonBareVarPatternBindDeclParser = try $ declAt $ do
  pat <- patternParser
  case pat of
    L _ VarPat {} -> failHere
    _
      | startsWithNPlusK pat -> failHere
    _ -> ValD noExtField . patternBind [] pat <$> equationRhsParser

startsWithNPlusK :: LPat GhcPs -> Bool
startsWithNPlusK (L _ pat) =
  case pat of
    NPlusKPat {} -> True
    ConPat _ _ (InfixCon _ lhs _) -> startsWithNPlusK lhs
    _ -> False

-- | 'GHC.Parser.Aihc.Internal.Decl.exprDeclEnabled'.
exprDeclEnabled :: P Bool
exprDeclEnabled = do
  th <- isExtensionEnabled TemplateHaskell
  thq <- isExtensionEnabled TemplateHaskellQuotes
  qq <- isExtensionEnabled QuasiQuotes
  pure (th || thq || qq)

-- | 'GHC.Parser.Aihc.Internal.Decl.exprDeclParser'.
--
-- Before @=@ or @|@, the expression is the start of a binding that has an
-- error. This parser then fails, thus the error stays in the binding.
exprDeclParser :: P PDecl
exprDeclParser = declAt $ do
  expr <- exprParser
  next <- peekTokenKind
  case next of
    Just TkReservedEquals -> failHere
    Just TkReservedPipe -> failHere
    _ -> pure (SpliceD noExtField (spliceDecl expr))

-- | A declaration splice. GHC's parser keeps the expression of @$(e)@ and
-- @$x@, and takes any other expression as a bare splice.
spliceDecl :: LHsExpr GhcPs -> SpliceDecl GhcPs
spliceDecl expr =
  case unLoc expr of
    HsUntypedSplice _ (HsUntypedSpliceExpr _ body) -> splice body DollarSplice
    HsTypedSplice _ (HsTypedSpliceExpr _ body) -> splice body DollarSplice
    _ -> splice expr BareSplice
  where
    splice body = SpliceDecl noExtField (lA (HsUntypedSpliceExpr noAnn body))

-- | 'GHC.Parser.Aihc.Internal.Decl.patternBindDeclParser'.
patternBindDeclParser :: P PDecl
patternBindDeclParser = try $ declAt $ do
  pat <- patternParser
  ValD noExtField . patternBind [] pat <$> equationRhsParser

-- | 'GHC.Parser.Aihc.Internal.Decl.typeSigOrPatternTypeSigDeclParser'.
typeSigOrPatternTypeSigDeclParser :: P PDecl
typeSigOrPatternTypeSigDeclParser = declAt (typedBindingOrSignatureParser typeSignatureParser)

-- | 'GHC.Parser.Aihc.Internal.Decl.valueDeclParser'.
valueDeclParser :: P PDecl
valueDeclParser = withSpan $ do
  (fixity, name, pats) <- functionHeadParser
  (\rhs span' -> PDecl (atSpan span' (ValD noExtField (functionBind span' fixity name pats rhs)))) <$> equationRhsParser

-------------------------------------------------------------------------------
-- Data and newtype declarations

-- | A declaration head: the name, the binders and the fixity.
data DeclHead = DeclHead !UnqualifiedName ![TyVarBinder] !LexicalFixity

-- | The name of a type constructor, a class or a type family.
lTcUName :: UnqualifiedName -> LocatedN RdrName
lTcUName = lTcName . qualifyName Nothing

qTyVars :: [TyVarBinder] -> LHsQTyVars GhcPs
qTyVars params = HsQTvs noExtField (map toQTyVarBndr params)

maybeContext :: [LType] -> Maybe (LHsContext GhcPs)
maybeContext [] = Nothing
maybeContext context = Just (hsContext context)

-- | The definition of a data type. GHC's tree keeps a @CTYPE@ pragma; this
-- parser does not.
hsDataDefn :: [LType] -> Maybe LType -> DataDefnCons (LConDecl GhcPs) -> HsDeriving GhcPs -> HsDataDefn GhcPs
hsDataDefn context kind cons derivs =
  HsDataDefn noAnn (maybeContext context) Nothing kind cons derivs

-- | 'GHC.Parser.Aihc.Internal.Decl.dataDeclParser'.
dataDeclParser :: P PDecl
dataDeclParser = declAt $ do
  expectedTok TkKeywordData
  _ctypePragma <- takePragma Just
  (context, DeclHead name params fixity, inlineKind) <- declHeadPreferringInlineKind typeDeclHeadParser
  (constructors, derivingClauses) <- gadtDataDeclParser <|> traditionalDataDeclParser
  pure $
    TyClD noExtField $
      DataDecl noExtField [] (lTcUName name) (qTyVars params) fixity $
        hsDataDefn (fromMaybe [] context) inlineKind (DataTypeCons False constructors) derivingClauses

traditionalDataDeclParser :: P ([LConDecl GhcPs], HsDeriving GhcPs)
traditionalDataDeclParser = do
  constructors <- optionalTokThen TkReservedEquals (dataConDeclParser `sepBy1` expectedTok TkReservedPipe)
  derivingClauses <- many derivingClauseParser
  pure (fromMaybe [] constructors, derivingClauses)

gadtDataDeclParser :: P ([LConDecl GhcPs], HsDeriving GhcPs)
gadtDataDeclParser = do
  constructors <- gadtWhereClauseParser
  derivingClauses <- many derivingClauseParser
  pure (constructors, derivingClauses)

-- | 'GHC.Parser.Aihc.Internal.Decl.newtypeDeclParser'.
newtypeDeclParser :: P PDecl
newtypeDeclParser = declAt $ do
  expectedTok TkKeywordNewtype
  _ctypePragma <- takePragma Just
  (context, DeclHead name params fixity, inlineKind) <- declHeadPreferringInlineKind typeDeclHeadParser
  (mConstructor, derivingClauses) <- gadtStyleNewtypeDecl <|> traditionalStyleNewtypeDecl
  constructor <- maybe (unsupported "newtype without a constructor") pure mConstructor
  pure $
    TyClD noExtField $
      DataDecl noExtField [] (lTcUName name) (qTyVars params) fixity $
        hsDataDefn (fromMaybe [] context) inlineKind (NewTypeCon constructor) derivingClauses
  where
    traditionalStyleNewtypeDecl = do
      constructor <- optionalTokThen TkReservedEquals dataConDeclParser
      derivingClauses <- many derivingClauseParser
      pure (constructor, derivingClauses)

    gadtStyleNewtypeDecl = do
      constructors <- gadtWhereClauseParser
      case constructors of
        [ctor] -> do
          derivingClauses <- many derivingClauseParser
          pure (Just ctor, derivingClauses)
        _ -> failHere

-- | 'GHC.Parser.Aihc.Internal.Decl.declHeadPreferringInlineKind'.
{-# INLINE declHeadPreferringInlineKind #-}
declHeadPreferringInlineKind :: P head -> P (Maybe [LType], head, Maybe LType)
declHeadPreferringInlineKind headParser =
  try
    ( do
        head' <- headParser
        inlineKind <- expectedTok TkReservedDoubleColon *> typeParser
        pure (Nothing, head', Just inlineKind)
    )
    <|> do
      (context, head') <- declHeadWithOptionalContext headParser
      inlineKind <- optionalTokThen TkReservedDoubleColon typeParser
      pure (context, head', inlineKind)

-- | 'GHC.Parser.Aihc.Internal.Decl.declHeadWithOptionalContext'.
{-# INLINE declHeadWithOptionalContext #-}
declHeadWithOptionalContext :: P head -> P (Maybe [LType], head)
declHeadWithOptionalContext headParser =
  try (startsWithDeclContext *> ((,) . Just <$> (declContextParser <* expectedTok TkReservedDoubleArrow) <*> headParser))
    <|> ((Nothing,) <$> headParser)

-- | 'GHC.Parser.Aihc.Internal.Decl.declContextParser'.
declContextParser :: P [LType]
declContextParser = contextItemsParserWith ContextPlain

-- | 'GHC.Parser.Aihc.Internal.Decl.contextPrefixDispatchList'.
contextPrefixDispatchList :: P [LType]
contextPrefixDispatchList =
  try (startsWithDeclContext *> declContextParser <* expectedTok TkReservedDoubleArrow) <|> pure []

-- | Fail if no @=>@ comes before the end of the declaration head or of the
-- constructor. Most declarations have no context, and a context parser would
-- make types that the parser then discards.
startsWithDeclContext :: P ()
startsWithDeclContext = tokenAhead test >>= guardP
  where
    {-# INLINE test #-}
    test kind =
      case kind of
        TkReservedDoubleArrow -> Just True
        TkReservedEquals -> Just False
        TkReservedPipe -> Just False
        TkSpecialSemicolon -> Just False
        TkKeywordWhere -> Just False
        TkKeywordDeriving -> Just False
        _ -> Nothing

-- | A Haskell 98 constructor.
h98 :: [TyVarBinder] -> [LType] -> LocatedN RdrName -> HsConDeclH98Details GhcPs -> ConDecl GhcPs
h98 foralls context name details =
  ConDeclH98 noAnn [] name (not (null foralls)) (map toInvisibleTyVarBndr foralls) (maybeContext context) details Nothing

-- | 'GHC.Parser.Aihc.Internal.Decl.dataConDeclParser'.
dataConDeclParser :: P (LConDecl GhcPs)
dataConDeclParser = label "constructor" $ withSpanAnn atSpan $ do
  (forallVars, context) <- dataConQualifiersParser
  tok <- peekToken
  case lexTokenKind tok of
    TkSpecialUnboxedLParen ->
      try (dataConInfixParser forallVars context)
        <|> unboxedConDeclParser forallVars context
    TkSpecialLBracket ->
      try (listConDeclParser forallVars context)
        <|> dataConInfixParser forallVars context
    _ ->
      try (dataConInfixParser forallVars context)
        <|> try (boxedTupleConDeclParser forallVars context)
        <|> dataConRecordOrPrefixParser forallVars context

-- | 'GHC.Parser.Aihc.Internal.Decl.dataConQualifiersParser'.
dataConQualifiersParser :: P ([TyVarBinder], [LType])
dataConQualifiersParser = do
  foralls <- forallBindersParser <|> pure []
  context <- contextPrefixDispatchList
  pure (foralls, context)

-- | 'GHC.Parser.Aihc.Internal.Decl.forallBindersParser'.
forallBindersParser :: P [TyVarBinder]
forallBindersParser = do
  expectedTok TkKeywordForall
  binders <- some explicitForallBinderParser
  expectedTok (TkVarSym ".")
  pure binders

listConDeclParser :: [TyVarBinder] -> [LType] -> P (ConDecl GhcPs)
listConDeclParser forallVars context = do
  expectedTok TkSpecialLBracket
  delimited (expectedTok TkSpecialRBracket)
  pure (h98 forallVars context (lA (getRdrName nilDataCon)) (PrefixCon noExtField []))

tupleCon :: [TyVarBinder] -> [LType] -> Boxity -> [BangTy] -> ConDecl GhcPs
tupleCon forallVars context boxity fields =
  h98 forallVars context (lA (getRdrName (tupleDataCon boxity (length fields)))) (PrefixCon noExtField (map conField fields))

unboxedSumCon :: [TyVarBinder] -> [LType] -> Int -> Int -> BangTy -> ConDecl GhcPs
unboxedSumCon forallVars context pos arity field =
  h98 forallVars context (lA (getRdrName (sumDataCon pos arity))) (PrefixCon noExtField [conField field])

-- | 'GHC.Parser.Aihc.Internal.Decl.boxedTupleConDeclParser'.
boxedTupleConDeclParser :: [TyVarBinder] -> [LType] -> P (ConDecl GhcPs)
boxedTupleConDeclParser forallVars context = do
  expectedTok TkSpecialLParen
  delimited $ do
    closedImmediately <- optionalTok TkSpecialRParen
    if closedImmediately
      then pure (tupleCon forallVars context Boxed [])
      else do
        firstField <- constructorArgParser
        expectedTok TkSpecialComma
        rest <- constructorArgParser `sepBy1` expectedTok TkSpecialComma
        expectedTok TkSpecialRParen
        pure (tupleCon forallVars context Boxed (firstField : rest))

-- | 'GHC.Parser.Aihc.Internal.Decl.unboxedConDeclParser'.
unboxedConDeclParser :: [TyVarBinder] -> [LType] -> P (ConDecl GhcPs)
unboxedConDeclParser forallVars context = do
  expectedTok TkSpecialUnboxedLParen
  delimited $ do
    closedImmediately <- optionalTok TkSpecialUnboxedRParen
    if closedImmediately
      then pure (tupleCon forallVars context Unboxed [])
      else do
        leadingPipes <- many (try (expectedTok TkReservedPipe))
        if not (null leadingPipes)
          then do
            field <- constructorArgParser
            trailingPipes <- many (expectedTok TkReservedPipe)
            expectedTok TkSpecialUnboxedRParen
            let pos = length leadingPipes + 1
                arity = length leadingPipes + 1 + length trailingPipes
            pure (unboxedSumCon forallVars context pos arity field)
          else do
            firstField <- constructorArgParser
            mSep <- optional (try ((Left () <$ expectedTok TkSpecialComma) <|> (Right () <$ expectedTok TkReservedPipe)))
            case mSep of
              Nothing -> do
                expectedTok TkSpecialUnboxedRParen
                pure (tupleCon forallVars context Unboxed [firstField])
              Just (Left ()) -> do
                rest <- constructorArgParser `sepBy1` expectedTok TkSpecialComma
                expectedTok TkSpecialUnboxedRParen
                pure (tupleCon forallVars context Unboxed (firstField : rest))
              Just (Right ()) -> do
                trailingPipes <- many (expectedTok TkReservedPipe)
                expectedTok TkSpecialUnboxedRParen
                let arity = 1 + 1 + length trailingPipes
                pure (unboxedSumCon forallVars context 1 arity firstField)

-- | 'GHC.Parser.Aihc.Internal.Decl.dataConRecordOrPrefixParser'.
dataConRecordOrPrefixParser :: [TyVarBinder] -> [LType] -> P (ConDecl GhcPs)
dataConRecordOrPrefixParser forallVars context = do
  name <- constructorUnqualifiedNameParser <|> parens operatorUnqualifiedNameParser
  hasFields <- nextTokenIs TkSpecialLBrace
  mRecordFields <-
    if hasFields
      then Just <$> recordFieldsParser
      else optional (try recordFieldsParserAfterLayoutSemicolon)
  case mRecordFields of
    Just fields -> pure (h98 forallVars context (lUName name) (RecCon noAnn (lA fields)))
    Nothing -> do
      args <- many constructorArgParser
      followed <- optional (try (lookAhead constructorOperatorParser))
      guardP (isNothing followed)
      pure (h98 forallVars context (lUName name) (PrefixCon noExtField (map conField args)))
  where
    -- The layout algorithm can put a virtual @;@ before a record block
    -- that starts a line.
    recordFieldsParserAfterLayoutSemicolon =
      layoutSemicolon >>= guardP >> recordFieldsParser

-- | 'GHC.Parser.Aihc.Internal.Decl.dataConInfixParser'.
dataConInfixParser :: [TyVarBinder] -> [LType] -> P (ConDecl GhcPs)
dataConInfixParser forallVars context = do
  hasOperator <- tokenAhead startsOperator
  guardP hasOperator
  lhs <- infixConstructorArgParser
  op <- constructorOperatorUnqualifiedNameParser <|> backtickConstructorUnqualifiedParser
  rhs <- infixConstructorArgParser
  pure (h98 forallVars context (lUName op) (InfixCon noExtField (conField lhs) (conField rhs)))
  where
    -- Most constructors are not infix. Without this check, the parser would
    -- parse the constructor and its fields as a type first.
    startsOperator kind =
      case kind of
        TkConSym {} -> Just True
        TkReservedColon -> Just True
        TkSpecialBacktick -> Just True
        TkSpecialLBrace -> Just False
        TkReservedEquals -> Just False
        TkReservedPipe -> Just False
        TkSpecialSemicolon -> Just False
        TkKeywordDeriving -> Just False
        _ -> Nothing
    backtickConstructorUnqualifiedParser = do
      expectedTok TkSpecialBacktick
      name <- constructorUnqualifiedNameParser
      expectedTok TkSpecialBacktick
      pure name

-- | 'GHC.Parser.Aihc.Internal.Decl.recordFieldsParser'.
recordFieldsParser :: P [LHsConDeclRecField GhcPs]
recordFieldsParser = do
  expectedTok TkSpecialLBrace
  braced (recordFieldDeclParser `sepEndBy` expectedTok TkSpecialComma <* expectedTok TkSpecialRBrace)

-- | 'GHC.Parser.Aihc.Internal.Decl.recordFieldDeclParser'.
recordFieldDeclParser :: P (LHsConDeclRecField GhcPs)
recordFieldDeclParser = withSpanAnn atSpan $ do
  names <- binderNameParser `sepBy1` expectedTok TkSpecialComma
  linearEnabled <- isExtensionEnabled LinearTypes
  mMult <- if linearEnabled then optional (expectedTok TkPrefixPercent *> typeAtomParser) else pure Nothing
  expectedTok TkReservedDoubleColon
  fieldTy <- bangTypeParserWith typeParser
  let spec = (conField fieldTy) {cdf_multiplicity = multAnn (maybe ArrowUnrestricted ArrowExplicit mMult)}
  pure (HsConDeclRecField noExtField (map (lA . fieldOcc . qualifyName Nothing) names) spec)

-- | 'GHC.Parser.Aihc.Internal.Decl.constructorArgParser'.
constructorArgParser :: P BangTy
constructorArgParser = try (notDeriving *> bangTypeParserWith typeAtomParser)

-- | 'GHC.Parser.Aihc.Internal.Decl.infixConstructorArgParser'.
infixConstructorArgParser :: P BangTy
infixConstructorArgParser = try (notDeriving *> bangTypeParserWith typeAppParser)

notDeriving :: P ()
notDeriving = do
  next <- peekTokenKind
  guardP (next /= Just TkKeywordDeriving)

-- | A field type with its unpackedness and strictness marks.
data BangTy = BangTy !SrcUnpackedness !SrcStrictness !LType

-- | 'GHC.Parser.Aihc.Internal.Decl.bangTypeParserWith'.
{-# INLINE bangTypeParserWith #-}
bangTypeParserWith :: P LType -> P BangTy
bangTypeParserWith typeP = withPragma unpackPragma $ \unpack -> do
  strict <- optionalTok TkPrefixBang
  isLazy <- optionalTok TkPrefixTilde
  ty <- typeP
  let !strictness
        | strict = SrcStrict
        | isLazy = SrcLazy
        | otherwise = NoSrcStrict
  pure (BangTy (fromMaybe NoSrcUnpack unpack) strictness ty)

-- | 'GHC.Parser.Aihc.Internal.Decl.unpackPragmaParser'.
unpackPragma :: Pragma -> Maybe SrcUnpackedness
unpackPragma p =
  case pragmaType p of
    PragmaUnpack UnpackPragma -> Just SrcUnpack
    PragmaUnpack NoUnpackPragma -> Just SrcNoUnpack
    _ -> Nothing

-- | A field of a constructor.
conField :: BangTy -> HsConDeclField GhcPs
conField bt =
  let (unpack, strictness, ty) = fieldBang bt
   in CDF conFieldExt unpack strictness (multAnn ArrowUnrestricted) ty Nothing

conFieldExt :: XConDeclField GhcPs
conFieldExt = ((EpaSpan noSrcSpan, noAnn, EpaSpan noSrcSpan), NoSourceText)

-- | The marks and the type of a field, as GHC's parser gives them. aihc
-- reads a strictness mark before a whole field type; GHC's parser reads it
-- before the first atom (as in @(!a) -> b@), and 'mkConDeclField' keeps the
-- marks of the field only when the mark is on the whole type.
fieldBang :: BangTy -> (SrcUnpackedness, SrcStrictness, LType)
fieldBang (BangTy unpack strictness ty@(L l t))
  | NoSrcStrict <- strictness = (unpack, NoSrcStrict, ty)
  | otherwise =
      case t of
        HsFunTy x arrow lhs rhs -> moved (HsFunTy x arrow (leading lhs) rhs)
        HsAppTy x fun arg -> moved (HsAppTy x (leading fun) arg)
        HsAppKindTy x fun arg -> moved (HsAppKindTy x (leading fun) arg)
        HsOpTy x lhs op rhs -> moved (HsOpTy x (leading lhs) op rhs)
        HsQualTy x (L _ (HsContext _ context@(_ : _))) body ->
          moved (HsQualTy x (hsContext [leading (contextTarget context)]) body)
        _ -> (unpack, strictness, ty)
  where
    moved t' = (NoSrcUnpack, NoSrcStrict, L l t')
    leading = leadingBanged unpack strictness
    contextTarget [single] = single
    contextTarget tys = lA (HsTupleTy noAnn HsBoxedOrConstraintTuple tys)

leadingBanged :: SrcUnpackedness -> SrcStrictness -> LType -> LType
leadingBanged unpack strictness ty@(L l t) =
  case t of
    HsAppTy x fun arg -> L l (HsAppTy x (leading fun) arg)
    HsAppKindTy x fun arg -> L l (HsAppKindTy x (leading fun) arg)
    HsOpTy x lhs op rhs -> L l (HsOpTy x (leading lhs) op rhs)
    _ -> lA (XHsType (HsBangTy noAnn (HsSrcBang NoSourceText unpack strictness) ty))
  where
    leading = leadingBanged unpack strictness

-- | 'GHC.Parser.Aihc.Internal.Decl.constructorOperatorParser'.
constructorOperatorParser :: P Name
constructorOperatorParser =
  symbolic <|> backtickConstructorIdentifierParser
  where
    symbolic =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkConSym op -> Just $! mkNameAt tok Nothing NameConSym op
          TkReservedColon -> Just $! mkNameAt tok Nothing NameConSym ":"
          TkQConSym modName op -> Just $! mkNameAt tok (Just modName) NameConSym op
          _ -> Nothing
    backtickConstructorIdentifierParser = do
      expectedTok TkSpecialBacktick
      op <- constructorNameParser
      expectedTok TkSpecialBacktick
      pure op

-- | 'GHC.Parser.Aihc.Internal.Decl.gadtWhereClauseParser'.
gadtWhereClauseParser :: P [LConDecl GhcPs]
gadtWhereClauseParser = whereClauseItemsParser gadtConDeclParser

-- | The body of a GADT constructor.
data GadtBody
  = GadtPrefixBody [(BangTy, ArrowKind)] LType
  | GadtRecordBody [LHsConDeclRecField GhcPs] LType

-- | 'GHC.Parser.Aihc.Internal.Decl.gadtConDeclParser'.
gadtConDeclParser :: P (LConDecl GhcPs)
gadtConDeclParser = label "constructor" $ withSpanAnn atSpan $ do
  names <- gadtConNameParser `sepBy1` expectedTok TkSpecialComma
  expectedTok TkReservedDoubleColon
  forallBinders <- many forallTelescopeParser
  context <- contextPrefixDispatchList
  gadtConDecl forallBinders context names <$> (gadtRecordBodyParser <|> gadtPrefixBodyParser)
  where
    gadtRecordBodyParser = do
      fields <- recordFieldsParser
      expectedTok TkReservedRightArrow
      GadtRecordBody fields <$> typeParser

    gadtPrefixBodyParser = do
      firstBang <- gadtBangTypeParser
      rest <- many ((,) <$> arrowKindParser <*> gadtBangTypeParser)
      case rest of
        [] -> pure (GadtPrefixBody [] (bangTyType firstBang))
        _ ->
          let allBangs = firstBang : map snd rest
              arrowKinds = map fst rest
           in pure (GadtPrefixBody (zip (init allBangs) arrowKinds) (bangTyType (last allBangs)))

    gadtBangTypeParser = bangTypeParserWith typeInfixParser

bangTyType :: BangTy -> LType
bangTyType (BangTy _ _ ty) = ty

-- | A GADT constructor. GHC's parser parses the type after the @::@ as one
-- signature type and splits it with 'splitLHsGadtTy' and 'splitHsFunType'
-- (see 'GHC.Parser.PostProcess.mkGadtDecl'). This builds the same signature
-- type from the parts and splits it the same way, so that parentheses and
-- @forall@ telescopes end up where GHC puts them.
gadtConDecl :: [Telescope] -> [LType] -> [UnqualifiedName] -> GadtBody -> ConDecl GhcPs
gadtConDecl foralls context names body =
  ConDeclGADT
    { con_g_ext = noAnn,
      con_modifiers = [],
      con_names = gadtNames,
      con_outer_bndrs = lA outerBndrs,
      con_inner_bndrs = innerBndrs,
      con_cxts = contexts,
      con_g_args = args,
      con_res_ty = resultTy,
      con_doc = Nothing
    }
  where
    gadtNames =
      case map lUName names of
        first : rest -> first :| rest
        [] -> error "gadtConDecl: no names"
    (outerBndrs, innerBndrs, contexts, rhoTy) =
      splitLHsGadtTy (hsTypeToHsSigType (foldr forallTy (qualTy bodyTy) foralls))
    forallTy tele inner = lA (HsForAllTy noExtField (forallTele tele) inner)
    qualTy inner = maybe inner (\ctx -> lA (HsQualTy noExtField ctx inner)) (maybeContext context)
    bodyTy =
      case body of
        GadtPrefixBody fields result ->
          foldr (\(bt, arrow) rest -> lA (HsFunTy noExtField (multAnn arrow) (gadtArgType bt) rest)) result fields
        GadtRecordBody fields result ->
          lA (HsFunTy noExtField (multAnn ArrowUnrestricted) (lA (XHsType (HsRecTy noAnn (noLoc fields)))) result)
    (args, resultTy) =
      case rhoTy of
        L _ (HsFunTy _ _ (L _ (XHsType (HsRecTy _ (L _ fields)))) result) -> (RecConGADT noAnn (lA fields), result)
        _ ->
          let (_, _, argTys, result) = splitHsFunType rhoTy
           in (PrefixConGADT noExtField argTys, result)

-- | An argument of a prefix GADT constructor, as GHC's parser parses it:
-- strictness and unpackedness marks make an 'HsBangTy', which
-- 'mkConDeclField' takes apart again.
gadtArgType :: BangTy -> LType
gadtArgType bt =
  case fieldBang bt of
    (NoSrcUnpack, NoSrcStrict, ty) -> ty
    (unpack, strictness, ty) -> lA (XHsType (HsBangTy noAnn (HsSrcBang NoSourceText unpack strictness) ty))

-- | 'GHC.Parser.Aihc.Internal.Decl.derivingClauseParser'.
derivingClauseParser :: P (LHsDerivingClause GhcPs)
derivingClauseParser = withSpanAnn atSpan $ do
  expectedTok TkKeywordDeriving
  strategy <- optional derivingStrategyWithoutViaParser
  classes <- (Right <$> parens (typeParser `sepEndBy` expectedTok TkSpecialComma)) <|> (Left <$> constructorNameParser)
  viaStrategy <- optional (derivingVia <$> derivingViaTypeParser)
  case (strategy, viaStrategy) of
    (Just _, Just _) -> failHere
    _ -> pure (HsDerivingClause noAnn (viaStrategy A.<|> strategy) (lA (derivingClauseTys classes)))
  where
    derivingClauseTys classes =
      case classes of
        Left name -> DctSingle noExtField (toSigType (atSpan (nameSourceSpan name) (HsTyVar noAnn NotPromoted (lTypeName NotPromoted name))))
        Right tys -> DctMulti noAnn (map toSigType tys)

derivingVia :: LType -> LDerivStrategy GhcPs
derivingVia ty = lA (ViaStrategy (XViaStrategyPs noAnn (toSigType ty)))

derivingViaTypeParser :: P LType
derivingViaTypeParser = varIdTok "via" *> typeParser

derivingStrategyParser :: P (LDerivStrategy GhcPs)
derivingStrategyParser =
  derivingStrategyWithoutViaParser
    <|> (derivingVia <$> try derivingViaTypeParser)

derivingStrategyWithoutViaParser :: P (LDerivStrategy GhcPs)
derivingStrategyWithoutViaParser =
  withSpanAnn atSpan $
    (StockStrategy noAnn <$ varIdTok "stock")
      <|> (NewtypeStrategy noAnn <$ expectedTok TkKeywordNewtype)
      <|> (AnyclassStrategy noAnn <$ varIdTok "anyclass")

-- | 'GHC.Parser.Aihc.Internal.Decl.standaloneDerivingDeclParser'.
standaloneDerivingDeclParser :: P PDecl
standaloneDerivingDeclParser = declAt $ do
  expectedTok TkKeywordDeriving
  strategy <- optional derivingStrategyParser
  expectedTok TkKeywordInstance
  (overlap, warning) <- overlapAndWarningPragmas
  forallBinders <- optional explicitForallParser
  (context, derivingHead) <- declHeadWithOptionalContext typeInfixParser
  when (isJust warning) (unsupported "deriving warning pragma")
  pure $
    DerivD noExtField $
      DerivDecl
        (Nothing, (noAnn, noAnn))
        (HsWC noExtField (instanceSigType (fromMaybe [] forallBinders) (fromMaybe [] context) derivingHead))
        strategy
        overlap

-- | The type of an instance or standalone deriving declaration.
instanceSigType :: [TyVarBinder] -> [LType] -> LType -> LHsSigType GhcPs
instanceSigType binders context headTy =
  lA (HsSig noExtField outer body)
  where
    outer =
      case binders of
        [] -> HsOuterImplicit noExtField
        _ -> HsOuterExplicit noAnn (map toInvisibleTyVarBndr binders)
    body =
      case context of
        [] -> headTy
        _ -> lA (HsQualTy noExtField (hsContext context) headTy)

-- | 'GHC.Parser.Aihc.Internal.Decl.defaultDeclParser'.
defaultDeclParser :: P PDecl
defaultDeclParser = declAt $ do
  expectedTok TkKeywordDefault
  tys <- parens (typeParser `sepEndBy` expectedTok TkSpecialComma)
  pure (DefD noExtField (DefaultDecl (noAnn, noAnn, noAnn) [] Nothing tys))

-------------------------------------------------------------------------------
-- Declaration heads

-- | 'GHC.Parser.Aihc.Internal.Decl.declHeadParserWith'.
declHeadParserWith :: P UnqualifiedName -> P DeclHead
declHeadParserWith opParser =
  try parenthesizedInfixDeclHeadParser
    <|> try parenthesizedPrefixDeclHeadParser
    <|> try infixDeclHeadParser
    <|> prefixDeclHeadParser
  where
    prefixDeclHeadParser = do
      name <- constructorUnqualifiedNameParser <|> parens operatorUnqualifiedNameParser
      params <- many declTypeParamParser
      pure (DeclHead name params Prefix)

    infixDeclHeadParser = do
      lhs <- declTypeParamParser
      op <- opParser
      rhs <- declTypeParamParser
      pure (DeclHead op [lhs, rhs] Infix)

    parenthesizedInfixDeclHeadParser = do
      (lhs, op, rhs) <- parens ((,,) <$> declTypeParamParser <*> opParser <*> declTypeParamParser)
      tailParams <- many declTypeParamParser
      pure (DeclHead op (lhs : rhs : tailParams) Infix)

    parenthesizedPrefixDeclHeadParser = do
      (name, params) <- parens ((,) <$> constructorUnqualifiedNameParser <*> some declTypeParamParser)
      tailParams <- many declTypeParamParser
      pure (DeclHead name (params <> tailParams) Prefix)

-- | 'GHC.Parser.Aihc.Internal.Decl.typeDeclHeadParser'.
typeDeclHeadParser :: P DeclHead
typeDeclHeadParser = declHeadParserWith typeSynonymOperatorParser
  where
    typeSynonymOperatorParser = symbolic <|> backtickIdentifier
    symbolic =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkVarSym op -> Just $! mkUnqualifiedNameAt tok NameVarSym op
          TkConSym op -> Just $! mkUnqualifiedNameAt tok NameConSym op
          TkReservedAt -> Just $! mkUnqualifiedNameAt tok NameVarSym "@"
          _ -> Nothing
    backtickIdentifier = do
      expectedTok TkSpecialBacktick
      op <- tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkVarId ident -> Just $! mkUnqualifiedNameAt tok NameVarId ident
          TkConId ident -> Just $! mkUnqualifiedNameAt tok NameConId ident
          _ -> Nothing
      expectedTok TkSpecialBacktick
      pure op

-- | 'GHC.Parser.Aihc.Internal.Decl.classHeadParser'.
classHeadParser :: P DeclHead
classHeadParser = declHeadParserWith (nameToUnqualified <$> typeFamilyOperatorParser)

-- | 'GHC.Parser.Aihc.Internal.Decl.declTypeParamParser'.
declTypeParamParser :: P TyVarBinder
declTypeParamParser = try invisibleDeclTypeParamParser <|> explicitForallBinderParser

invisibleDeclTypeParamParser :: P TyVarBinder
invisibleDeclTypeParamParser = withSpan $ do
  expectedTok TkTypeApp
  plain <|> kinded
  where
    name =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkVarId ident -> Just ident
          TkQVarId modName ident -> Just (modName <> "." <> ident)
          TkKeywordUnderscore -> Just "_"
          _ -> Nothing
    plain = do
      ident <- name
      pure (\span' -> TyVarBinder span' ident Nothing False True)
    kinded = do
      expectedTok TkSpecialLParen
      delimited $ do
        ident <- name
        expectedTok TkReservedDoubleColon
        kind <- typeParser
        expectedTok TkSpecialRParen
        pure (\span' -> TyVarBinder span' ident (Just kind) False True)

-- | 'GHC.Parser.Aihc.Internal.Decl.explicitForallBinderParser'.
explicitForallBinderParser :: P TyVarBinder
explicitForallBinderParser = withSpan (plain <|> kinded)
  where
    plain = do
      ident <- typeParamBinderNameParser
      pure (\span' -> TyVarBinder span' ident Nothing False False)
    kinded = do
      expectedTok TkSpecialLParen
      delimited $ do
        ident <- typeParamBinderNameParser
        expectedTok TkReservedDoubleColon
        kind <- typeParser
        expectedTok TkSpecialRParen
        pure (\span' -> TyVarBinder span' ident (Just kind) False False)

-- | 'GHC.Parser.Aihc.Internal.Decl.explicitForallParser'.
explicitForallParser :: P [TyVarBinder]
explicitForallParser = forallBindersParser

typeParamBinderNameParser :: P Text
typeParamBinderNameParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkVarId name
        | isTypeVarName name -> Just name
      TkKeywordUnderscore -> Just "_"
      _ -> Nothing
  where
    isTypeVarName name =
      case T.uncons name of
        Just (c, _) -> c == '_' || isLower c
        Nothing -> False

-------------------------------------------------------------------------------
-- Classes and instances

-- | The declarations of a class or instance body, without the pragmas that
-- GHC's lexer makes comments.
bodyDecls :: [PDecl] -> [LHsDecl GhcPs]
bodyDecls items = groupBinds [decl | PDecl decl <- items]

-- | 'GHC.Parser.Aihc.Internal.Decl.classDeclParser'.
classDeclParser :: P PDecl
classDeclParser = declAt $ do
  expectedTok TkKeywordClass
  (context, DeclHead name params fixity) <- declHeadWithOptionalContext classHeadParser
  classFundeps <- try classFundepsParser <|> pure []
  items <- whereClauseItemsParser classDeclItemParser <|> pure []
  pure $
    TyClD noExtField $
      ClassDecl
        { tcdCExt = (noAnn, EpNoLayout),
          tcdModifiers = [],
          tcdCtxt = hsContext <$> context,
          tcdLName = lTcUName name,
          tcdTyVars = qTyVars params,
          tcdFixity = fixity,
          tcdFDs = classFundeps,
          tcdDecls = bodyDecls items
        }

classFundepsParser :: P [LHsFunDep GhcPs]
classFundepsParser = do
  expectedTok TkReservedPipe
  classFundepParser `sepBy1` expectedTok TkSpecialComma

classFundepParser :: P (LHsFunDep GhcPs)
classFundepParser = withSpanAnn atSpan $ do
  determinedBy <- many lowerIdentifierParser
  expectedTok TkReservedRightArrow
  determines <- many lowerIdentifierParser
  pure (FunDep noAnn (map lTyVarName determinedBy) (map lTyVarName determines))

lTyVarName :: Text -> LocatedN RdrName
lTyVarName = lA . tyVarRdrName

lowerIdentifierParser :: P Text
lowerIdentifierParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkVarId ident -> Just ident
      TkQVarId modName ident -> Just (modName <> "." <> ident)
      _ -> Nothing

-- | 'GHC.Parser.Aihc.Internal.Decl.whereClauseItemsParser'.
{-# INLINE whereClauseItemsParser #-}
whereClauseItemsParser :: P a -> P [a]
whereClauseItemsParser itemParser = do
  expectedTok TkKeywordWhere
  bracedSemiSep BlockStrict itemParser <|> plainSemiSep1 itemParser <|> pure []

-- | 'GHC.Parser.Aihc.Internal.Decl.classDeclItemParser'.
classDeclItemParser :: P PDecl
classDeclItemParser = do
  pending <- pendingPragmas
  case pending of
    _ : _ -> pragmaDeclParser
    [] -> classDeclOrdinaryItemParser

classDeclOrdinaryItemParser :: P PDecl
classDeclOrdinaryItemParser = do
  (tokKind, nextTokKind) <- lookAhead peekTwoTokenKinds
  typeSigPrefix <- startsWithTypeSig
  case tokKind of
    TkKeywordInfix -> fixityItemParser
    TkKeywordInfixl -> fixityItemParser
    TkKeywordInfixr -> fixityItemParser
    TkKeywordData -> classDataFamilyDeclParser
    TkKeywordDefault -> classDefaultSigItemParser
    TkKeywordType
      | nextTokKind == TkKeywordInstance -> classDefaultTypeInstParser True
      | otherwise -> try classTypeFamilyDeclParser <|> classDefaultTypeInstParser False
    _
      | typeSigPrefix -> typeSigItemParser
      | otherwise -> valueItemParser

classDefaultSigItemParser :: P PDecl
classDefaultSigItemParser = declAt $ do
  expectedTok TkKeywordDefault
  name <- binderNameParser
  expectedTok TkReservedDoubleColon
  ty <- typeSignatureParser
  pure (SigD noExtField (ClassOpSig noAnn True [lUName name] (toSigType ty)))

-- | The overlap pragma and the warning pragma after @instance@.
overlapAndWarningPragmas :: P (Maybe (LocatedA (OverlapMode GhcPs)), Maybe Pragma)
overlapAndWarningPragmas = takeTwoPragmas overlapPragma warningPragma

-- | 'GHC.Parser.Aihc.Internal.Decl.instanceOverlapPragmaParser'.
overlapPragma :: Pragma -> Maybe (LocatedA (OverlapMode GhcPs))
overlapPragma p =
  case pragmaType p of
    PragmaInstanceOverlap overlap ->
      Just . lA . ($ (NoSourceText, noAnn)) $
        case overlap of
          S.Overlapping -> Overlapping
          S.Overlappable -> Overlappable
          S.Overlaps -> Overlaps
          S.Incoherent -> Incoherent
    _ -> Nothing

-- | 'GHC.Parser.Aihc.Internal.Decl.instanceDeclParser'.
instanceDeclParser :: P PDecl
instanceDeclParser = declAt $ do
  expectedTok TkKeywordInstance
  (overlap, warning) <- overlapAndWarningPragmas
  forallBinders <- optional explicitForallParser
  (context, instanceHead) <- declHeadWithOptionalContext typeInfixParser
  items <- whereClauseItemsParser instanceDeclItemParser <|> pure []
  when (isJust warning) (unsupported "instance warning pragma")
  pure $
    InstD noExtField . ClsInstD noExtField $
      ClsInstDecl
        { cid_ext = (Nothing, noAnn),
          cid_modifiers = [],
          cid_poly_ty = instanceSigType (fromMaybe [] forallBinders) (fromMaybe [] context) instanceHead,
          cid_decls = bodyDecls items,
          cid_overlap_mode = overlap
        }

-- | 'GHC.Parser.Aihc.Internal.Decl.instanceDeclItemParser'.
instanceDeclItemParser :: P PDecl
instanceDeclItemParser = do
  pending <- pendingPragmas
  case pending of
    _ : _ -> pragmaDeclParser
    [] -> do
      tok <- peekToken
      typeSigPrefix <- startsWithTypeSig
      case lexTokenKind tok of
        TkKeywordInfix -> fixityItemParser
        TkKeywordInfixl -> fixityItemParser
        TkKeywordInfixr -> fixityItemParser
        TkKeywordData -> instanceDataFamilyInstParser False
        TkKeywordNewtype -> instanceDataFamilyInstParser True
        TkKeywordType -> instanceTypeFamilyInstParser
        _
          | typeSigPrefix -> typeSigItemParser
          | otherwise -> valueItemParser

fixityItemParser :: P PDecl
fixityItemParser = declAt $ do
  (assoc, prec, mNamespace, ops) <- fixityDeclPartsParser
  pure (SigD noExtField (FixSig noAnn (fixitySig assoc mNamespace prec ops)))

-- | A method signature of a class or instance body.
typeSigItemParser :: P PDecl
typeSigItemParser = declAt $ do
  (names, ty) <- typedSignaturePrefixParser typeSignatureParser
  pure (SigD noExtField (ClassOpSig noAnn False (map lUName names) (toSigType ty)))

valueItemParser :: P PDecl
valueItemParser = withSpan $ do
  (fixity, name, pats) <- functionHeadParser
  (\rhs !span' -> PDecl (atSpan span' (ValD noExtField (functionBind span' fixity name pats rhs)))) <$> equationRhsParser

-------------------------------------------------------------------------------
-- Names

constructorUnqualifiedNameParser :: P UnqualifiedName
constructorUnqualifiedNameParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkConId ident -> Just $! mkUnqualifiedNameAt tok NameConId ident
      _ -> Nothing

constructorOperatorUnqualifiedNameParser :: P UnqualifiedName
constructorOperatorUnqualifiedNameParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkConSym op -> Just $! mkUnqualifiedNameAt tok NameConSym op
      TkReservedColon -> Just $! mkUnqualifiedNameAt tok NameConSym ":"
      _ -> Nothing

constructorNameParser :: P Name
constructorNameParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkConId ident -> Just $! mkNameAt tok Nothing NameConId ident
      TkQConId modName ident -> Just $! mkNameAt tok (Just modName) NameConId ident
      _ -> Nothing

-------------------------------------------------------------------------------
-- RULES pragmas

-- | 'GHC.Parser.Aihc.Internal.Decl.rulesDeclParser'.
rulesDeclParser :: P PDecl
rulesDeclParser = declAt $ do
  expectedTok (TkPragmaOpen "RULES")
  rules <- semiSep ruleDeclParser
  expectedTok TkPragmaClose
  pure (RuleD noExtField (HsRules (noAnn, NoSourceText) rules))

-- | A binder of a rule: its name and its type.
data RuleBinder = RuleBinder !SrcSpan !UnqualifiedName !(Maybe LType)

-- | 'GHC.Parser.Aihc.Internal.Decl.ruleDeclParser'.
ruleDeclParser :: P (LRuleDecl GhcPs)
ruleDeclParser = withSpanAnn atSpan $ do
  name <- stringTextParser
  activation <- optional ruleActivationParser
  binders <- ruleForallParser <|> pure []
  (typeBinders, termBinders) <-
    ( do
        termBinders <- ruleForallParser
        pure (map ruleBinderToTyVarBinder binders, termBinders)
    )
      <|> pure ([], binders)
  lhs <- exprParser
  expectedTok TkReservedEquals
  rhs <- exprParser
  pure
    HsRule
      { rd_ext = (noAnn, NoSourceText),
        rd_name = lA (textHText name),
        rd_act = fromMaybe AlwaysActive activation,
        rd_bndrs =
          RuleBndrs
            { rb_ext = noAnn,
              rb_tyvs =
                case typeBinders of
                  [] -> Nothing
                  _ -> Just (map (toTyVarBndr ()) typeBinders),
              rb_tmvs = map ruleBndr termBinders
            },
        rd_lhs = lhs,
        rd_rhs = rhs
      }
  where
    ruleBndr (RuleBinder sp binder mTy) =
      atSpan sp $
        case mTy of
          Nothing -> RuleBndr noAnn (lUName binder)
          Just ty -> RuleBndrSig noAnn (lUName binder) (HsPS noAnn ty)

-- | 'GHC.Parser.Aihc.Internal.Decl.ruleActivationParser'.
ruleActivationParser :: P ActivationGhc
ruleActivationParser = do
  expectedTok TkSpecialLBracket
  delimited $ do
    activation <-
      (ruleTildeParser *> (ActiveBefore <$> rulePhaseParser <|> pure NeverActive))
        <|> (ActiveAfter <$> rulePhaseParser)
    expectedTok TkSpecialRBracket
    pure activation
  where
    ruleTildeParser =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkPrefixTilde -> Just ()
          TkVarSym "~" -> Just ()
          _ -> Nothing
    rulePhaseParser =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkInteger n _ | n >= 0 && n <= fromIntegral (maxBound :: Int) -> Just (fromInteger n)
          _ -> Nothing

-- | 'GHC.Parser.Aihc.Internal.Decl.ruleForallParser'.
ruleForallParser :: P [RuleBinder]
ruleForallParser = do
  expectedTok TkKeywordForall
  binders <- many ruleBinderParser
  expectedTok (TkVarSym ".")
  pure binders
  where
    ruleBinderParser =
      withSpan $
        ( do
            name <- ruleBinderNameParser
            pure (\span' -> RuleBinder span' name Nothing)
        )
          <|> ( do
                  expectedTok TkSpecialLParen
                  delimited $ do
                    name <- ruleBinderNameParser
                    expectedTok TkReservedDoubleColon
                    ty <- typeParser
                    expectedTok TkSpecialRParen
                    pure (\span' -> RuleBinder span' name (Just ty))
              )
    ruleBinderNameParser =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkVarId ident -> Just $! mkUnqualifiedNameAt tok NameVarId ident
          _ -> Nothing

ruleBinderToTyVarBinder :: RuleBinder -> TyVarBinder
ruleBinderToTyVarBinder (RuleBinder sp name mTy) =
  TyVarBinder sp (unqualifiedNameText name) mTy False False

-------------------------------------------------------------------------------
-- Foreign declarations

data ForeignDirection = ForeignImportDir | ForeignExportDir

-- | 'GHC.Parser.Aihc.Internal.Decl.foreignDeclParser'.
foreignDeclParser :: P PDecl
foreignDeclParser = declAt $ do
  expectedTok TkKeywordForeign
  direction <-
    (ForeignImportDir <$ expectedTok TkKeywordImport)
      <|> (ForeignExportDir <$ varIdTok "export")
  cc <-
    (CCallConv <$ varIdTok "ccall")
      <|> (StdCallConv <$ varIdTok "stdcall")
      <|> (CApiConv <$ varIdTok "capi")
      <|> (PrimCallConv <$ varIdTok "prim")
      <|> (JavaScriptCallConv <$ varIdTok "javascript")
  safety <-
    case direction of
      ForeignImportDir ->
        optional
          ( (PlaySafe <$ varIdTok "safe")
              <|> (PlayRisky <$ varIdTok "unsafe")
              <|> (PlayInterruptible <$ varIdTok "interruptible")
          )
      ForeignExportDir -> pure Nothing
  entity <- optional stringTextParser
  name <- binderNameParser
  expectedTok TkReservedDoubleColon
  ty <- typeSignatureParser
  let lname = lUName name
      sig = toSigType ty
  pure . ForD noExtField $
    case direction of
      ForeignImportDir ->
        let (header, importSpec) = foreignImportSpec entity
         in ForeignImport (noAnn, noAnn, noAnn) [] lname sig (CImport (lA NoSourceText) (lA cc) (lA (fromMaybe PlaySafe safety)) header importSpec)
      ForeignExportDir ->
        -- GHC uses the entity string as it is, or the name if the string
        -- is empty or missing (see 'GHC.Parser.PostProcess.mkExport').
        let label' =
              case entity of
                Just text | not (T.null text) -> text
                _ -> unqualifiedNameText name
         in ForeignExport (noAnn, noAnn, noAnn) [] lname sig (CExport (lA NoSourceText) (lA (CExportStatic (textHText label') cc)))

-- | The entity string of a foreign import, as aihc-parser reads it.
foreignImportSpec :: Maybe Text -> (Maybe (Header GhcPs), CImportSpec GhcPs)
foreignImportSpec mEntity =
  case mEntity of
    Nothing -> (Nothing, CFunction (staticTarget ""))
    Just txt
      | txt == "dynamic" -> (Nothing, CFunction (DynamicTarget noExtField))
      | txt == "wrapper" -> (Nothing, CWrapper)
      | txt == "static" -> (Nothing, CFunction (staticTarget "static"))
      | Just rest <- T.stripPrefix "static " txt -> (Nothing, CFunction (staticTarget rest))
      | txt == "&" -> (Nothing, CLabel (textHText "&"))
      | Just rest <- T.stripPrefix "&" txt -> (Nothing, CLabel (textHText rest))
      | otherwise ->
          case T.words txt of
            [headerName, symbol]
              | ".h" `T.isSuffixOf` headerName ->
                  (Just (Header NoSourceText (textHText headerName)), CFunction (staticTarget symbol))
            _ -> (Nothing, CFunction (staticTarget txt))
  where
    staticTarget name = StaticTarget NoSourceText (textHText name) ForeignFunction

-------------------------------------------------------------------------------
-- Type synonyms, kind signatures and role annotations

-- | 'GHC.Parser.Aihc.Internal.Decl.typeDeclarationParser'.
typeDeclarationParser :: P PDecl
typeDeclarationParser = declAt $ do
  expectedTok TkKeywordType
  DeclHead name params fixity <- typeDeclHeadParser
  nextTok <- anySingle
  case lexTokenKind nextTok of
    TkReservedDoubleColon
      | null params ->
          KindSigD noExtField . StandaloneKindSig noAnn (lTcUName name) . toSigType <$> typeParser
    TkReservedEquals -> do
      body <- typeParser
      pure (TyClD noExtField (SynDecl noAnn (lTcUName name) (qTyVars params) fixity body))
    _ -> failHere

-- | 'GHC.Parser.Aihc.Internal.Decl.roleAnnotationDeclParser'.
roleAnnotationDeclParser :: P PDecl
roleAnnotationDeclParser = declAt $ do
  expectedTok TkKeywordType
  varIdTok "role"
  typeName <- constructorUnqualifiedNameParser <|> parens constructorOperatorUnqualifiedNameParser
  roles <- many roleParser
  pure (RoleAnnotD noExtField (RoleAnnotDecl noAnn (lTcUName typeName) roles))
  where
    roleParser =
      withSpanAnn atSpan $
        (Just Hs.Nominal <$ varIdTok "nominal")
          <|> (Just Hs.Representational <$ varIdTok "representational")
          <|> (Just Hs.Phantom <$ varIdTok "phantom")
          <|> (Nothing <$ expectedTok TkKeywordUnderscore)

-------------------------------------------------------------------------------
-- Type data

-- | 'GHC.Parser.Aihc.Internal.Decl.typeDataDeclParser'. The constructors of
-- a @type data@ declaration are in 'tcClsName' (see
-- 'GHC.Parser.PostProcess.checkNewOrData').
typeDataDeclParser :: P PDecl
typeDataDeclParser = declAt $ do
  expectedTok TkKeywordType
  expectedTok TkKeywordData
  DeclHead name params fixity <- typeDeclHeadParser
  inlineKind <- optionalTokThen TkReservedDoubleColon typeParser
  constructors <- whereClauseItemsParser gadtTypeDataConDeclParser <|> traditionalStyle
  pure $
    TyClD noExtField $
      DataDecl noExtField [] (lTcUName name) (qTyVars params) fixity $
        hsDataDefn [] inlineKind (DataTypeCons True (map typeDataCon constructors)) []
  where
    traditionalStyle =
      fromMaybe [] <$> optionalTokThen TkReservedEquals (typeDataConDeclParser `sepBy1` expectedTok TkReservedPipe)
    typeDataCon (L l con) =
      L l $
        case con of
          ConDeclGADT {con_names = names} -> con {con_names = fmap (fmap promote) names}
          ConDeclH98 {con_name = conName} -> con {con_name = fmap promote conName}
          XConDecl {} -> con
    promote name = fromMaybe name (promoteRdrName name)

-- | 'GHC.Parser.Aihc.Internal.Decl.typeDataConDeclParser'.
typeDataConDeclParser :: P (LConDecl GhcPs)
typeDataConDeclParser = label "constructor" $ withSpanAnn atSpan $ do
  (forallVars, context) <- dataConQualifiersParser
  try (prefixParser forallVars context) <|> infixParser forallVars context
  where
    prefixParser forallVars context = do
      conName <- constructorUnqualifiedNameParser <|> parens constructorOperatorUnqualifiedNameParser
      args <- many typeDataConArgParser
      followed <- optional (try (lookAhead constructorOperatorParser))
      guardP (isNothing followed)
      pure (h98 forallVars context (lUName conName) (PrefixCon noExtField (map conField args)))
    infixParser forallVars context = do
      lhs <- typeDataConArgParser
      op <- constructorOperatorUnqualifiedNameParser <|> backtickConstructor
      rhs <- typeDataConArgParser
      pure (h98 forallVars context (lUName op) (InfixCon noExtField (conField lhs) (conField rhs)))
    backtickConstructor = do
      expectedTok TkSpecialBacktick
      name <- constructorUnqualifiedNameParser
      expectedTok TkSpecialBacktick
      pure name

typeDataConArgParser :: P BangTy
typeDataConArgParser = plainBangType <$> typeAtomParser

plainBangType :: LType -> BangTy
plainBangType = BangTy NoSrcUnpack NoSrcStrict

-- | 'GHC.Parser.Aihc.Internal.Decl.gadtTypeDataConDeclParser'.
gadtTypeDataConDeclParser :: P (LConDecl GhcPs)
gadtTypeDataConDeclParser = withSpanAnn atSpan $ do
  names <- gadtConNameParser `sepBy1` expectedTok TkSpecialComma
  expectedTok TkReservedDoubleColon
  forallBinders <- many forallTelescopeParser
  context <- contextPrefixDispatchList
  gadtConDecl forallBinders context names <$> bodyParser
  where
    bodyParser = do
      firstTy <- typeAppParser
      rest <- many ((,) <$> arrowKindParser <*> typeAppParser)
      case rest of
        [] -> pure (GadtPrefixBody [] firstTy)
        _ ->
          let allTys = firstTy : map snd rest
              arrowKinds = map fst rest
           in pure (GadtPrefixBody (zip (map plainBangType (init allTys)) arrowKinds) (last allTys))

gadtConNameParser :: P UnqualifiedName
gadtConNameParser =
  constructorUnqualifiedNameParser
    <|> parens constructorOperatorUnqualifiedNameParser

-------------------------------------------------------------------------------
-- Type families

-- | 'GHC.Parser.Aihc.Internal.Decl.typeFamilyDeclParser'.
typeFamilyDeclParser :: P PDecl
typeFamilyDeclParser =
  declAt (TyClD noExtField . FamDecl noExtField <$> typeFamilyDeclBodyParser TopLevel True)

-- | 'GHC.Parser.Aihc.Internal.Decl.typeFamilyDeclBodyParser'. The argument is
-- 'True' if the @family@ keyword is required.
typeFamilyDeclBodyParser :: TopLevelFlag -> Bool -> P (FamilyDecl GhcPs)
typeFamilyDeclBodyParser topLevel familyRequired = do
  expectedTok TkKeywordType
  explicitFamilyKeyword <-
    if familyRequired
      then True <$ varIdTok "family"
      else optionalTok (TkVarId "family")
  DeclHead name params fixity <- declHeadParserWith (nameToUnqualified <$> typeFamilyOperatorParser)
  (resultSig, injectivity) <- typeFamilyResultSigParser explicitFamilyKeyword
  equations <-
    if familyRequired
      then optional (try (whereClauseItemsParser typeFamilyEqParser))
      else pure Nothing
  let info = maybe (OpenTypeFamily noExtField) (ClosedTypeFamily noAnn . Just) equations
  pure (FamilyDecl noAnn info topLevel (lTcUName name) (qTyVars params) fixity (lA resultSig) injectivity)

-- | 'GHC.Parser.Aihc.Internal.Decl.typeFamilyResultSigParser'.
typeFamilyResultSigParser :: Bool -> P (FamilyResultSig GhcPs, Maybe (LInjectivityAnn GhcPs))
typeFamilyResultSigParser explicitFamily =
  fromMaybe (NoSig noExtField, Nothing) <$> optional (kindSigParser <|> namedSigParser)
  where
    kindSigParser = (\kind -> (KindSig noExtField kind, Nothing)) <$> (expectedTok TkReservedDoubleColon *> typeParser)
    namedSigParser = do
      expectedTok TkReservedEquals
      result <- namedResultBinderParser
      mInjectivity <- optional typeFamilyInjectivityParser
      let sig = TyVarSig noExtField (toTyVarBndr () result)
      case mInjectivity of
        Just injectivity -> pure (sig, Just injectivity)
        Nothing
          | explicitFamily -> pure (sig, Nothing)
          | otherwise -> failHere
    namedResultBinderParser =
      withSpan $
        ( do
            ident <- lowerIdentifierParser
            pure (\span' -> TyVarBinder span' ident Nothing False False)
        )
          <|> ( do
                  expectedTok TkSpecialLParen
                  delimited $ do
                    ident <- lowerIdentifierParser
                    expectedTok TkReservedDoubleColon
                    kind <- typeParser
                    expectedTok TkSpecialRParen
                    pure (\span' -> TyVarBinder span' ident (Just kind) False False)
              )

-- | 'GHC.Parser.Aihc.Internal.Decl.typeFamilyInjectivityParser'.
typeFamilyInjectivityParser :: P (LInjectivityAnn GhcPs)
typeFamilyInjectivityParser = withSpanAnn atSpan $ do
  expectedTok TkReservedPipe
  result <- lowerIdentifierParser
  expectedTok TkReservedRightArrow
  determined <- some lowerIdentifierParser
  pure (InjectivityAnn noAnn (lTyVarName result) (map lTyVarName determined))

-- | 'GHC.Parser.Aihc.Internal.Decl.typeFamilyEqParser'.
typeFamilyEqParser :: P (LTyFamInstEqn GhcPs)
typeFamilyEqParser = withSpanAnn atSpan $ do
  forallBinders <- explicitForallParser <|> pure []
  (headForm, lhs) <- typeFamilyLhsParser
  expectedTok TkReservedEquals
  rhs <- typeParser
  tyFamInstEqn forallBinders headForm lhs rhs

-- | The equation of a type family instance.
tyFamInstEqn :: [TyVarBinder] -> LexicalFixity -> LType -> LType -> P (TyFamInstEqn GhcPs)
tyFamInstEqn forallBinders headForm lhs rhs = do
  (name, args, fixity) <- familyLhsParts headForm lhs
  pure (FamEqn ([], [], noAnn) name (outerFamBndrs forallBinders) (map (HsValArg noExtField) args) fixity rhs)

outerFamBndrs :: [TyVarBinder] -> HsOuterFamEqnTyVarBndrs GhcPs
outerFamBndrs binders =
  case binders of
    [] -> HsOuterImplicit noExtField
    _ -> HsOuterExplicit noAnn (map (toTyVarBndr ()) binders)

-- | The name, the arguments and the fixity of the left-hand side of a type
-- or data family instance. The prefix form takes the spine of type
-- applications through parentheses.
familyLhsParts :: LexicalFixity -> LType -> P (LocatedN RdrName, [LType], LexicalFixity)
familyLhsParts form lhs =
  case form of
    Infix
      | L _ (HsOpTy _ left (L _ (HsTyVar _ _ (L l op))) right) <- peelTypeHead lhs ->
          pure (L l (tcRdrName op), [left, right], Infix)
    _ -> do
      let (fun, args) = typeAppSpine lhs []
      name <- typeHeadName fun
      pure (name, args, Prefix)
  where
    typeAppSpine ty args =
      case unLoc ty of
        HsAppTy _ fun arg -> typeAppSpine fun (arg : args)
        HsParTy _ inner -> typeAppSpine inner args
        _ -> (ty, args)

-- | The name of a type family at the head of an equation.
typeHeadName :: LType -> P (LocatedN RdrName)
typeHeadName ty =
  case peelTypeHead ty of
    L _ (HsTyVar _ _ (L l name))
      | isTypeVariable name || isExactOrOrig name -> unsupported "type family head"
      | otherwise -> pure (L l (tcRdrName name))
    L _ (HsOpTy _ _ (L _ (HsTyVar _ _ (L l op))) _) -> pure (L l (tcRdrName op))
    _ -> unsupported "type family head"
  where
    isTypeVariable name = isRdrTyVar name && not (isQual name)
    isExactOrOrig name =
      case name of
        Exact {} -> True
        Orig {} -> True
        _ -> False

-- | Without parentheses.
peelTypeHead :: LType -> LType
peelTypeHead (L _ (HsParTy _ inner)) = peelTypeHead inner
peelTypeHead ty = ty

-- | The name of a type constructor in 'tcClsName', as GHC's parser gives the
-- name of a type family in an equation.
tcRdrName :: RdrName -> RdrName
tcRdrName name =
  case name of
    Unqual occ -> Unqual (tcOcc occ)
    Qual m occ -> Qual m (tcOcc occ)
    _ -> name
  where
    tcOcc occ
      | isTcClsNameSpace (occNameSpace occ) = occ
      | otherwise = mkOccNameFS tcClsName (occNameFS occ)

-- | 'GHC.Parser.Aihc.Internal.Decl.typeFamilyLhsParser'.
typeFamilyLhsParser :: P (LexicalFixity, LType)
typeFamilyLhsParser = do
  lhs <- typeAppParser
  hasInfixTail <- optional (lookAhead typeInfixOperatorParser)
  case hasInfixTail of
    Just _ -> do
      rest <- many ((,) <$> typeInfixOperatorParser <*> typeAppParser)
      pure (Infix, foldInfixR infixType lhs rest)
    Nothing -> pure (Prefix, lhs)

-- | 'GHC.Parser.Aihc.Internal.Decl.dataFamilyDeclParser'.
dataFamilyDeclParser :: P PDecl
dataFamilyDeclParser = declAt $ do
  expectedTok TkKeywordData
  varIdTok "family"
  TyClD noExtField . FamDecl noExtField <$> dataFamilyDeclBody TopLevel

-- | The head and the kind of a data family.
dataFamilyDeclBody :: TopLevelFlag -> P (FamilyDecl GhcPs)
dataFamilyDeclBody topLevel = do
  DeclHead name params fixity <- typeDeclHeadParser
  kind <- optionalTokThen TkReservedDoubleColon typeParser
  pure (FamilyDecl noAnn (DataFamily noExtField) topLevel (lTcUName name) (qTyVars params) fixity (lA (maybe (NoSig noExtField) (KindSig noExtField) kind)) Nothing)

-- | 'GHC.Parser.Aihc.Internal.Decl.typeFamilyInstParser'.
typeFamilyInstParser :: P PDecl
typeFamilyInstParser = declAt $ do
  expectedTok TkKeywordType
  expectedTok TkKeywordInstance
  InstD noExtField . TyFamInstD noExtField <$> typeFamilyInstBodyParser

typeFamilyInstBodyParser :: P (TyFamInstDecl GhcPs)
typeFamilyInstBodyParser = do
  forallBinders <- explicitForallParser <|> pure []
  (headForm, lhs) <- typeFamilyLhsParser
  expectedTok TkReservedEquals
  rhs <- typeParser
  TyFamInstDecl (noAnn, noAnn) <$> tyFamInstEqn forallBinders headForm lhs rhs

-- | A data family instance. GHC's parser takes the fixity from the head
-- after the parentheses.
dataFamInstDecl :: Bool -> [TyVarBinder] -> LType -> Maybe LType -> [LConDecl GhcPs] -> HsDeriving GhcPs -> P (DataFamInstDecl GhcPs)
dataFamInstDecl isNewtype forallBinders head' kind constructors derivingClauses = do
  let form =
        case peelTypeHead head' of
          L _ HsOpTy {} -> Infix
          _ -> Prefix
  (name, args, fixity) <- familyLhsParts form head'
  let cons
        | isNewtype, con : _ <- constructors = NewTypeCon con
        | otherwise = DataTypeCons False constructors
  pure $
    DataFamInstDecl $
      FamEqn ([], [], noAnn) name (outerFamBndrs forallBinders) (map (HsValArg noExtField) args) fixity $
        hsDataDefn [] kind cons derivingClauses

-- | 'GHC.Parser.Aihc.Internal.Decl.dataFamilyInstParser'.
dataFamilyInstParser :: P PDecl
dataFamilyInstParser = declAt $ do
  expectedTok TkKeywordData
  expectedTok TkKeywordInstance
  forallBinders <- explicitForallParser <|> pure []
  (_, head') <- typeFamilyLhsParser
  kind <- optionalTokThen TkReservedDoubleColon typeParser
  (constructors, derivingClauses) <- gadtDataDeclParser <|> traditionalDataDeclParser
  InstD noExtField . DataFamInstD noExtField <$> dataFamInstDecl False forallBinders head' kind constructors derivingClauses

-- | 'GHC.Parser.Aihc.Internal.Decl.newtypeFamilyInstParser'.
newtypeFamilyInstParser :: P PDecl
newtypeFamilyInstParser = declAt $ do
  expectedTok TkKeywordNewtype
  expectedTok TkKeywordInstance
  forallBinders <- explicitForallParser <|> pure []
  (_, head') <- typeFamilyLhsParser
  kind <- optionalTokThen TkReservedDoubleColon typeParser
  (constructor, derivingClauses) <- newtypeFamilyInstBodyParser
  InstD noExtField . DataFamInstD noExtField <$> dataFamInstDecl True forallBinders head' kind [constructor] derivingClauses

-- | 'GHC.Parser.Aihc.Internal.Decl.newtypeFamilyInstBodyParser'.
newtypeFamilyInstBodyParser :: P (LConDecl GhcPs, HsDeriving GhcPs)
newtypeFamilyInstBodyParser = gadtStyle <|> traditionalStyle
  where
    traditionalStyle = do
      expectedTok TkReservedEquals
      constructor <- dataConDeclParser
      derivingClauses <- many derivingClauseParser
      pure (constructor, derivingClauses)
    gadtStyle = do
      constructors <- gadtWhereClauseParser
      case constructors of
        [constructor] -> do
          derivingClauses <- many derivingClauseParser
          pure (constructor, derivingClauses)
        _ -> failHere

-- | 'GHC.Parser.Aihc.Internal.Decl.classTypeFamilyDeclParser'.
classTypeFamilyDeclParser :: P PDecl
classTypeFamilyDeclParser =
  declAt (TyClD noExtField . FamDecl noExtField <$> typeFamilyDeclBodyParser NotTopLevel False)

-- | 'GHC.Parser.Aihc.Internal.Decl.classDataFamilyDeclParser'.
classDataFamilyDeclParser :: P PDecl
classDataFamilyDeclParser = declAt $ do
  expectedTok TkKeywordData
  TyClD noExtField . FamDecl noExtField <$> dataFamilyDeclBody NotTopLevel

-- | 'GHC.Parser.Aihc.Internal.Decl.classDefaultTypeInstParser''. The argument
-- is 'True' if the @instance@ keyword is required.
classDefaultTypeInstParser :: Bool -> P PDecl
classDefaultTypeInstParser requireInstance = declAt $ do
  expectedTok TkKeywordType
  when requireInstance (expectedTok TkKeywordInstance)
  InstD noExtField . TyFamInstD noExtField <$> typeFamilyInstBodyParser

-- | 'GHC.Parser.Aihc.Internal.Decl.instanceTypeFamilyInstParser'.
instanceTypeFamilyInstParser :: P PDecl
instanceTypeFamilyInstParser = declAt $ do
  expectedTok TkKeywordType
  _ <- optionalTok TkKeywordInstance
  InstD noExtField . TyFamInstD noExtField <$> typeFamilyInstBodyParser

-- | 'GHC.Parser.Aihc.Internal.Decl.instanceDataFamilyInstParser' and
-- 'GHC.Parser.Aihc.Internal.Decl.instanceNewtypeFamilyInstParser'. The argument
-- is 'True' for @newtype@.
instanceDataFamilyInstParser :: Bool -> P PDecl
instanceDataFamilyInstParser isNewtype = declAt $ do
  expectedTok (if isNewtype then TkKeywordNewtype else TkKeywordData)
  _ <- optionalTok TkKeywordInstance
  (_, head') <- typeFamilyLhsParser
  kind <- optionalTokThen TkReservedDoubleColon typeParser
  (constructors, derivingClauses) <-
    if isNewtype
      then (\(c, d) -> ([c], d)) <$> newtypeFamilyInstBodyParser
      else gadtDataDeclParser <|> traditionalDataDeclParser
  InstD noExtField . DataFamInstD noExtField <$> dataFamInstDecl isNewtype [] head' kind constructors derivingClauses

-------------------------------------------------------------------------------
-- Pattern synonyms

-- | 'GHC.Parser.Aihc.Internal.Decl.patternSynonymParser'.
patternSynonymParser :: P PDecl
patternSynonymParser = try patternSynonymSigDeclParser <|> patternSynonymDeclParser

patternSynonymSigDeclParser :: P PDecl
patternSynonymSigDeclParser = declAt $ do
  expectedTok TkKeywordPattern
  names <- patSynNameParser `sepBy1` expectedTok TkSpecialComma
  expectedTok TkReservedDoubleColon
  ty <- typeSignatureParser
  pure (SigD noExtField (PatSynSig noAnn (map lUName names) (toSigType ty)))

patSynNameParser :: P UnqualifiedName
patSynNameParser =
  constructorUnqualifiedNameParser
    <|> (nameToUnqualified <$> parens constructorOperatorParser)

-- | A variable of a pattern synonym's left-hand side.
patSynVar :: Text -> LIdP GhcPs
patSynVar = lA . mkRdrUnqual . mkVarOccFS . textFS

patternSynonymDeclParser :: P PDecl
patternSynonymDeclParser = declAt $ do
  expectedTok TkKeywordPattern
  (name, args) <- try infixLhs <|> recordOrPrefixLhs
  (dir, pat) <- dirAndPat name
  pure (ValD noExtField (PatSynBind noExtField (PSB noAnn (lUName name) args pat dir)))
  where
    infixLhs = do
      lhs <- lowerIdentifierParser
      op <- constructorOperatorParser
      rhs <- lowerIdentifierParser
      pure (nameToUnqualified op, InfixCon noExtField (patSynVar lhs) (patSynVar rhs))
    recordOrPrefixLhs = do
      name <- patSynNameParser
      mFields <- optional recordFields
      case mFields of
        Just fields ->
          pure (name, RecCon noAnn [RecordPatSynField (fieldOcc (nameFromVar field)) (patSynVar field) | field <- fields])
        Nothing -> do
          args <- many lowerIdentifierParser
          pure (name, PrefixCon noExtField (map patSynVar args))
    nameFromVar field = Name Nothing NameVarId field noSrcSpan
    recordFields = do
      expectedTok TkSpecialLBrace
      braced (lowerIdentifierParser `sepEndBy` expectedTok TkSpecialComma <* expectedTok TkSpecialRBrace)
    dirAndPat name =
      ( do
          expectedTok TkReservedEquals
          pat <- patternParser
          pure (ImplicitBidirectional, pat)
      )
        <|> ( do
                expectedTok TkReservedLeftArrow
                pat <- patternParser
                mMatches <- optional (whereClauseItemsParser (patSynWhereMatch name))
                case mMatches of
                  Nothing -> pure (Unidirectional, pat)
                  Just matches -> pure (ExplicitBidirectional (matchGroup matches), pat)
            )

-- | 'GHC.Parser.Aihc.Internal.Decl.patSynWhereMatch'. The equations of an
-- explicitly bidirectional pattern synonym are matches of the pattern
-- synonym's name (see 'GHC.Parser.PostProcess.mkPatSynMatchGroup').
patSynWhereMatch :: UnqualifiedName -> P (LMatch GhcPs (LHsExpr GhcPs))
patSynWhereMatch name = withSpanAnn atSpan $ do
  (fixity, pats) <- try infixHead <|> try parenthesizedInfixHead <|> prefixHead
  rhs <- equationRhsParser
  pure (Match noExtField (FunRhs (lUName name) fixity NoSrcStrict noAnn) (lA pats) rhs)
  where
    prefixHead = do
      _ <- patSynNameParser
      pats <- many apatParser
      pure (Prefix, pats)
    infixHead = do
      lhsPat <- lpatParser
      _ <- constructorInfixOperatorNameParser
      rhsPat <- lpatParser
      pure (Infix, [lhsPat, rhsPat])
    parenthesizedInfixHead = do
      expectedTok TkSpecialLParen
      (lhsPat, rhsPat) <- delimited $ do
        lhsPat <- lpatParser
        _ <- constructorInfixOperatorNameParser
        rhsPat <- lpatParser
        expectedTok TkSpecialRParen
        pure (lhsPat, rhsPat)
      tailPats <- many apatParser
      pure (Infix, [lhsPat, rhsPat] <> tailPats)

-- | 'GHC.Parser.Aihc.Internal.Common.constructorInfixOperatorNameParser'.
constructorInfixOperatorNameParser :: P UnqualifiedName
constructorInfixOperatorNameParser = constructorOperatorUnqualifiedNameParser <|> backtick
  where
    backtick = do
      expectedTok TkSpecialBacktick
      op <- constructorUnqualifiedNameParser
      expectedTok TkSpecialBacktick
      pure op

-- | 'GHC.Parser.Aihc.Internal.Decl.typeFamilyOperatorParser'.
typeFamilyOperatorParser :: P Name
typeFamilyOperatorParser = operatorNameParser <|> backtick
  where
    backtick = do
      expectedTok TkSpecialBacktick
      op <- constructorNameParser
      expectedTok TkSpecialBacktick
      pure op

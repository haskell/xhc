{-# LANGUAGE GHC2021, ImplicitPrelude #-}
-- Vendored from aihc-parser 1d4e4eedbd7a8838efe2141a592fd91cc0e3eb54 (src-flat/Aihc/Parser/Internal/Flat/Pattern.hs) by utils/vendor-aihc-parser.sh,
-- and patched for xhc to build GHC's syntax tree (see "GHC.Parser.Aihc.Build").
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : GHC.Parser.Aihc.Internal.Flat.Pattern
-- Description : Patterns for the flat parser
--
-- This module is a port of "GHC.Parser.Aihc.Internal.Pattern". Each parser has
-- the name of the megaparsec parser that it copies. xhc's copy builds GHC's
-- patterns.
module GHC.Parser.Aihc.Internal.Flat.Pattern
  ( patternParser,
    caseAltPatternParser,
    nPlusKOrPatParser,
    patParser,
    apatParser,
    checkPattern,
    binderNameParser,
    identifierUnqualifiedNameParser,
    operatorUnqualifiedNameParser,
    isConLikeName,
    lpatParser,
    tokenLiteralExpr,
    literalPat,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import GHC.Builtin.WiredIn.Types (consDataCon, nilDataCon, tupleDataCon)
import GHC.Hs
import GHC.Parser.Aihc.Build
import GHC.Parser.Aihc.Internal.Flat.Common
import {-# SOURCE #-} GHC.Parser.Aihc.Internal.Flat.Expr (atomExprParser, exprParser)
import GHC.Parser.Aihc.Internal.Flat.Monad
import GHC.Parser.Aihc.Internal.Flat.Tokens (Token, lexTokenKind, lexTokenText)
import GHC.Parser.Aihc.Internal.Flat.Type (typeParser)
import GHC.Parser.Aihc.Internal.Testing (LexTokenKind (..))
import GHC.Parser.Aihc.Syntax (Extension (..), NumericType (..))
import GHC.Types.Name.Occurrence (isVarOcc, occNameFS)
import GHC.Types.SourceText (SourceText (..))
import GHC.Types.Name.Reader (RdrName, getRdrName, isExact, isQual, isRdrDataCon, isUnqual, rdrNameOcc)
import GHC.Types.SrcLoc (GenLocated (..), unLoc)
import GHC.Utils.Lexeme (isLexVarId)

type LPatPs = LPat GhcPs

type LExprPs = LHsExpr GhcPs

-------------------------------------------------------------------------------
-- Expressions as patterns

-- | The result of 'checkPatternExpr'. A failure wins over unsupported syntax,
-- as in aihc-parser, whose @checkPattern@ fails for the whole expression and
-- whose conversion rejects the unsupported syntax only in a pattern.
data Check a
  = CheckFail
  | CheckUnsupported !Text
  | CheckOk a

instance Functor Check where
  fmap f check =
    case check of
      CheckOk a -> CheckOk (f a)
      CheckFail -> CheckFail
      CheckUnsupported what -> CheckUnsupported what

instance Applicative Check where
  pure = CheckOk
  CheckOk f <*> CheckOk a = CheckOk (f a)
  CheckFail <*> _ = CheckFail
  _ <*> CheckFail = CheckFail
  CheckUnsupported what <*> _ = CheckUnsupported what
  _ <*> CheckUnsupported what = CheckUnsupported what

-- | 'GHC.Parser.Aihc.Internal.CheckPattern.checkPattern': convert an expression
-- to a pattern, or fail without consuming a token.
checkPattern :: LExprPs -> P LPatPs
checkPattern expr = do
  nPlusK <- isExtensionEnabled NPlusKPatterns
  case checkPatternExpr nPlusK expr of
    CheckOk pat -> pure pat
    CheckFail -> failHere
    CheckUnsupported what -> unsupported what

-- | 'GHC.Parser.Aihc.Internal.CheckPattern.checkPatternWith' on the
-- expressions that this parser builds, with the conversion of the pattern
-- that aihc-parser's function gives. The 'Bool' is 'True' when NPlusKPatterns
-- is on.
checkPatternExpr :: Bool -> LExprPs -> Check LPatPs
checkPatternExpr nPlusK (L l expr) =
  case expr of
    HsHole {} -> ok (WildPat noExtField)
    HsVar _ name@(L _ rdr)
      | isRdrDataCon rdr -> ok (ConPat noExtField name (PrefixCon noExtField []))
      | isQual rdr -> CheckFail
      | otherwise -> ok (VarPat noExtField name)
    HsEmbTy _ (HsWC _ ty) -> ok (EmbTyPat noAnn (HsTP noExtField ty))
    HsPar _ inner -> L l . ParPat parAnn <$> check inner
    -- @e -> p@: see the view pattern of 'GHC.Parser.Aihc.Internal.Flat.Expr'.
    HsFunArr _ _ view inner -> L l . ViewPat noAnn view <$> check inner
    ExplicitTuple _ args boxity -> (\pats -> L l (TuplePat noAnn pats boxity)) <$> traverse tupleElem args
    ExplicitList _ elems -> L l . ListPat noAnn <$> traverse check elems
    ExplicitSum _ alt arity inner -> (\pat -> L l (SumPat noAnn pat alt arity)) <$> check inner
    OpApp _ lhs (L _ (HsVar _ op@(L _ opName))) rhs
      | isRdrDataCon opName ->
          (\lp rp -> L l (ConPat noExtField op (InfixCon noExtField lp rp))) <$> check lhs <*> check rhs
      | nPlusK,
        Just pat <- nPlusKPattern lhs opName rhs ->
          ok pat
    ExprWithTySig _ inner sig -> (\pat -> L l (SigPat noAnn pat (HsPS noAnn (sigWcTypeType sig)))) <$> check inner
    NegApp _ inner _ -> L l <$> negLitPattern inner
    HsApp {} -> appPattern [] False (L l expr)
    HsAppType {} -> appPattern [] False (L l expr)
    RecordCon _ con@(L _ conName) (HsRecFields _ fields dotdot)
      | isExact conName,
        conName /= consRdrName ->
          CheckFail
      | otherwise ->
          (\pats -> L l (ConPat noExtField con (RecCon noAnn (HsRecFields noAnn pats dotdot)))) <$> traverse recordField fields
    HsOverLit {} -> ok (literalPat expr)
    HsLit {} -> ok (literalPat expr)
    HsUntypedSplice _ splice -> ok (SplicePat noExtField splice)
    _ -> CheckFail
  where
    ok pat = CheckOk (L l pat)
    check = checkPatternExpr nPlusK
    tupleElem arg =
      case arg of
        Present _ e -> check e
        Missing _ -> CheckFail
    -- A punned field has the placeholder of GHC's parser. aihc-parser
    -- checks the field name as a variable, which cannot be qualified.
    recordField (L fl (HsFieldBind ann lhs rhs pun))
      | pun =
          if isQual (unLoc (foLabel (unLoc lhs)))
            then CheckFail
            else CheckOk (L fl (HsFieldBind ann lhs (lA (VarPat noExtField (lA punRdrName))) pun))
      | otherwise = (\pat -> L fl (HsFieldBind ann lhs pat pun)) <$> check rhs
    -- An application of a constructor. aihc-parser keeps type arguments of a
    -- constructor, which its conversion does not support, except those of a
    -- tuple constructor such as @(,)@, which it drops.
    appPattern args hasTypeArgs (L _ e) =
      case e of
        HsApp _ fun arg -> appPattern (arg : args) hasTypeArgs fun
        HsAppType _ fun _ -> appPattern args True fun
        HsVar _ con@(L _ conName)
          | isRdrDataCon conName,
            not (isUnitOrNil conName) ->
              let builtin = isExact conName && conName /= consRdrName
                  build pats = L l (ConPat noExtField con (PrefixCon noExtField pats))
               in case traverse check args of
                    CheckOk pats
                      | hasTypeArgs && not builtin -> CheckUnsupported "constructor pattern with type arguments"
                      | otherwise -> CheckOk (build pats)
                    CheckFail -> CheckFail
                    CheckUnsupported what -> CheckUnsupported what
        -- aihc-parser fails for a function that is not a constructor.
        _ -> CheckFail

-- | The type of a signature, as the parser read it.
sigWcTypeType :: LHsSigWcType GhcPs -> LHsType GhcPs
sigWcTypeType (HsWC _ (L l (HsSig _ outer body))) =
  case outer of
    HsOuterImplicit {} -> body
    HsOuterExplicit _ binders -> L l (HsForAllTy noExtField (HsForAllInvis noAnn binders) body)

consRdrName :: RdrName
consRdrName = getRdrName consDataCon

-- | @[]@ and @()@ are no constructors that a pattern applies: aihc-parser
-- reads them as an empty list and an empty tuple.
isUnitOrNil :: RdrName -> Bool
isUnitOrNil con =
  con == getRdrName nilDataCon
    || con == getRdrName (tupleDataCon Boxed 0)
    || con == getRdrName (tupleDataCon Unboxed 0)

-- | @-1@ in a pattern. aihc-parser's conversion gives a negative literal
-- with an 'NPat', and the plain literal for a primitive one.
negLitPattern :: LExprPs -> Check (Pat GhcPs)
negLitPattern (L _ expr) =
  case expr of
    HsOverLit _ lit -> CheckOk (NPat noAnn (lA lit) (Just noSyntaxExpr) noSyntaxExpr)
    HsLit _ lit | isNumericPrimLit lit -> CheckOk (LitPat noExtField lit)
    _ -> CheckFail

isNumericPrimLit :: HsLit GhcPs -> Bool
isNumericPrimLit lit =
  case lit of
    HsIntPrim {} -> True
    HsWordPrim {} -> True
    HsInt8Prim {} -> True
    HsInt16Prim {} -> True
    HsInt32Prim {} -> True
    HsInt64Prim {} -> True
    HsWord8Prim {} -> True
    HsWord16Prim {} -> True
    HsWord32Prim {} -> True
    HsWord64Prim {} -> True
    HsFloatPrim {} -> True
    HsDoublePrim {} -> True
    _ -> False

-- | @n+1@: an unqualified @+@, an unqualified variable and an integer
-- literal.
nPlusKPattern :: LExprPs -> RdrName -> LExprPs -> Maybe (Pat GhcPs)
nPlusKPattern lhs op rhs
  | isUnqual op,
    occNameFS (rdrNameOcc op) == "+",
    L _ (HsVar _ var@(L _ varName)) <- lhs,
    isUnqual varName,
    isVarOcc (rdrNameOcc varName),
    isLexVarId (occNameFS (rdrNameOcc varName)),
    L _ (HsOverLit _ lit@(OverLit _ HsIntegral {})) <- rhs =
      Just (NPlusKPat noAnn var (lA lit) lit noSyntaxExpr noSyntaxExpr)
  | otherwise = Nothing

-- | The pattern of a literal expression.
literalPat :: HsExpr GhcPs -> Pat GhcPs
literalPat expr =
  case expr of
    HsOverLit _ lit -> NPat noAnn (lA lit) Nothing noSyntaxExpr
    HsLit _ lit -> LitPat noExtField lit
    _ -> WildPat noExtField

-- | The literal of a token, as an expression.
tokenLiteralExpr :: Token -> Maybe (HsExpr GhcPs)
tokenLiteralExpr tok =
  case lexTokenKind tok of
    TkInteger i nt -> Just (integerExpr i nt (lexTokenText tok))
    TkFloat x ft -> Just (floatExpr x ft (lexTokenText tok))
    TkChar x -> Just (HsLit noExtField (HsChar NoSourceText x))
    TkCharHash x _ -> Just (HsLit noExtField (HsCharPrim NoSourceText x))
    TkString x -> Just (HsLit noExtField (stringLit x))
    TkStringHash x _ -> Just (HsLit noExtField (stringPrimLit x))
    _ -> Nothing

-------------------------------------------------------------------------------
-- Patterns

-- | 'GHC.Parser.Aihc.Internal.Pattern.patternParser'.
patternParser :: P LPatPs
patternParser = do
  pat <- nPlusKOrPatParser
  mType <- optionalTokThen TkReservedDoubleColon typeParser
  pure $ case mType of
    Nothing -> pat
    Just ty -> joinSpans pat ty (SigPat noAnn pat (HsPS noAnn ty))

-- | 'GHC.Parser.Aihc.Internal.Pattern.caseAltPatternParser'.
caseAltPatternParser :: P LPatPs
caseAltPatternParser = do
  orPatterns <- isExtensionEnabled OrPatterns
  if orPatterns
    then withSpanAnn orPattern $ (,) <$> nPlusKOrPatParser <*> many (orPatternSemicolon *> nPlusKOrPatParser)
    else nPlusKOrPatParser
  where
    orPattern _ (pat, []) = pat
    orPattern sp (first, alts) = atSpan sp (OrPat noExtField (first :| alts))

-- | The @;@ between two alternatives of an or-pattern. It can be a virtual
-- token: see 'CtxBracket'.
orPatternSemicolon :: P ()
orPatternSemicolon = layoutSemicolon >>= guardP

-- | 'GHC.Parser.Aihc.Internal.Pattern.nPlusKOrPatParser'.
nPlusKOrPatParser :: P LPatPs
nPlusKOrPatParser = do
  enabled <- isExtensionEnabled NPlusKPatterns
  isNPlusK <- if enabled then startsNPlusKPattern else pure False
  if isNPlusK
    then do
      lhs <- nPlusKPatternParser
      rest <- many ((,) <$> conOperatorParser <*> lpatParser)
      pure (foldl buildInfixPattern lhs rest)
    else patParser

startsNPlusKPattern :: P Bool
startsNPlusKPattern = do
  tokens <- optional . try . lookAhead $ (,,) <$> anySingle <*> anySingle <*> anySingle
  pure $
    case tokens of
      Just (varTok, plusTok, intTok) ->
        case (lexTokenKind varTok, lexTokenKind plusTok, lexTokenKind intTok) of
          (TkVarId {}, TkVarSym "+", TkInteger _ TInteger) -> True
          _ -> False
      Nothing -> False

nPlusKPatternParser :: P LPatPs
nPlusKPatternParser = withSpanAnn atSpan $ do
  name <-
    tokenSatisfy $ \tok ->
      case lexTokenKind tok of
        TkVarId ident -> Just $! mkUnqualifiedNameAt tok NameVarId ident
        _ -> Nothing
  expectedTok (TkVarSym "+")
  lit <- tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkInteger i _ -> Just (atSpan (tokenSpan tok) (mkHsIntegral (integralLit i (lexTokenText tok))))
      _ -> Nothing
  pure (NPlusKPat noAnn (lUName name) lit (unLoc lit) noSyntaxExpr noSyntaxExpr)

-- | 'GHC.Parser.Aihc.Internal.Pattern.patParser'.
patParser :: P LPatPs
patParser = do
  lhs <- lpatParser
  rest <- many ((,) <$> conOperatorParser <*> lpatParser)
  pure (foldl buildInfixPattern lhs rest)

buildInfixPattern :: LPatPs -> (Name, LPatPs) -> LPatPs
buildInfixPattern lhs (op, rhs) = joinSpans lhs rhs (ConPat noExtField (lName op) (InfixCon noExtField lhs rhs))

-- | 'GHC.Parser.Aihc.Internal.Pattern.conOperatorParser'.
conOperatorParser :: P Name
conOperatorParser =
  label "constructor operator" $
    symbolicConOp <||> backtickConOp
  where
    symbolicConOp =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkConSym op -> Just $! mkNameAt tok Nothing NameConSym op
          TkQConSym modName op -> Just $! mkNameAt tok (Just modName) NameConSym op
          TkReservedColon -> Just $! mkNameAt tok Nothing NameConSym ":"
          _ -> Nothing
    backtickConOp =
      try $
        expectedTok TkSpecialBacktick *> constructorNameParser <* expectedTok TkSpecialBacktick

constructorNameParser :: P Name
constructorNameParser =
  label "constructor name" $ tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkConId ident -> Just $! mkNameAt tok Nothing NameConId ident
      TkQConId modName ident -> Just $! mkNameAt tok (Just modName) NameConId ident
      _ -> Nothing

-- | 'GHC.Parser.Aihc.Internal.Pattern.lpatParser'. A constructor takes the
-- arguments after it.
lpatParser :: P LPatPs
lpatParser =
  negativeLiteralPatternParser <||> do
    first <- apatParser
    case first of
      L _ (ConPat x con (PrefixCon y []))
        | isPatternAppHead (unLoc con) -> do
            args <- many apatParser
            pure $ case args of
              [] -> first
              _ -> joinSpans first (last args) (ConPat x con (PrefixCon y args))
      _ -> pure first

-- | Whether a constructor of an atomic pattern takes arguments: not @()@ or
-- @[]@, which aihc-parser reads as an empty tuple and an empty list.
isPatternAppHead :: RdrName -> Bool
isPatternAppHead con = not (isUnitOrNil con)

-- | 'GHC.Parser.Aihc.Internal.Pattern.apatParser'.
--
-- The parser peeks at the token one time. Only an identifier or an open
-- parenthesis can start an as-pattern, thus the parser tries the
-- as-pattern parser only for these tokens.
apatParser :: P LPatPs
apatParser =
  do
    tok <- peekTokenOf "pattern"
    case lexTokenKind tok of
      TkVarId {} -> asApatOr 1 tok
      TkConId {} -> asApatOr 1 tok
      -- An operator in parentheses can be the name.
      TkSpecialLParen -> asApatOr 3 tok
      _ -> nonAsApatParserWithToken tok
  where
    asApatOr atOffset tok = do
      hasAt <- hasReservedAt atOffset
      if hasAt
        then asApatParser <|> nonAsApatParserWithToken tok
        else nonAsApatParserWithToken tok

-- | 'True' if the token at the offset from the next token is @\@@. This
-- ignores the layout rule, thus the caller must also use a parser that does
-- not ignore it.
hasReservedAt :: Int -> P Bool
hasReservedAt offset = do
  kind <- peekRawTokenKindAt offset
  pure $! case kind of
    Just TkReservedAt -> True
    _ -> False

-- | 'GHC.Parser.Aihc.Internal.Pattern.asApatParser'.
asApatParser :: P LPatPs
asApatParser = withSpanAnn atSpan $ do
  name <- try (binderNameParser <* expectedTok TkReservedAt)
  AsPat noAnn (lUName name) <$> apatParser

-- | 'GHC.Parser.Aihc.Internal.Pattern.nonAsApatParser'.
--
-- The caller peeked at the token.
nonAsApatParserWithToken :: Token -> P LPatPs
nonAsApatParserWithToken tok =
  case lexTokenKind tok of
    TkPrefixBang -> strictPatternParser
    TkPrefixTilde -> irrefutablePatternParser
    TkKeywordUnderscore -> let !r = atSpan (tokenSpan tok) (WildPat noExtField) in r <$ takePeeked tok
    TkInteger {} -> literalPattern
    TkFloat {} -> literalPattern
    TkChar {} -> literalPattern
    TkCharHash {} -> literalPattern
    TkString {} -> literalPattern
    TkStringHash {} -> literalPattern
    TkSpecialLBracket -> listPatternParser
    TkSpecialLParen -> parenOrTuplePatternParser
    TkSpecialUnboxedLParen -> unboxedParenPatternParser
    TkKeywordType -> do
      explicitNamespacesEnabled <- isExtensionEnabled ExplicitNamespaces
      requiredTypeArgumentsEnabled <- isExtensionEnabled RequiredTypeArguments
      if explicitNamespacesEnabled || requiredTypeArgumentsEnabled
        then explicitTypePatternParser
        else varOrConPattern
    TkTypeApp -> do
      typeAbstractionsEnabled <- isExtensionEnabled TypeAbstractions
      if typeAbstractionsEnabled then typeBinderPatternParser else varOrConPattern
    TkQuasiQuote quoter body ->
      let !r = atSpan (tokenSpan tok) (SplicePat noExtField (quasiQuoteSplice quoter body)) in r <$ takePeeked tok
    TkTHSplice -> do
      thAny <- thAnyEnabled
      if thAny then thSplicePatternParser else varOrConPattern
    _ -> varOrConPattern
  where
    varOrConPattern = varOrConPatternWithToken tok
    literalPattern =
      case tokenLiteralExpr tok of
        Just lit -> let !r = atSpan (tokenSpan tok) (literalPat lit) in r <$ takePeeked tok
        Nothing -> failHere

-- | 'GHC.Parser.Aihc.Internal.Pattern.explicitTypePatternParser'.
explicitTypePatternParser :: P LPatPs
explicitTypePatternParser = withSpanAnn atSpan $ do
  expectedTok TkKeywordType
  EmbTyPat noAnn . HsTP noExtField <$> typeParser

-- | 'GHC.Parser.Aihc.Internal.Pattern.thSplicePatternParser'.
thSplicePatternParser :: P LPatPs
thSplicePatternParser = withSpanAnn atSpan $ do
  expectedTok TkTHSplice
  tok <- peekToken
  case lexTokenKind tok of
    TkKeywordType -> failHere
    _ -> SplicePat noExtField . HsUntypedSpliceExpr noAnn <$> atomExprParser

-- | 'GHC.Parser.Aihc.Internal.Pattern.typeBinderPatternParser'. xhc does not
-- build these yet.
typeBinderPatternParser :: P LPatPs
typeBinderPatternParser = unsupported "type binder pattern"

strictPatternParser :: P LPatPs
strictPatternParser = withSpanAnn atSpan $ do
  expectedTok TkPrefixBang
  BangPat noAnn <$> apatParser

irrefutablePatternParser :: P LPatPs
irrefutablePatternParser = withSpanAnn atSpan $ do
  expectedTok TkPrefixTilde
  LazyPat noAnn <$> apatParser

-- | A negative literal. aihc-parser's conversion gives the plain literal for
-- a primitive one.
negativeLiteralPatternParser :: P LPatPs
negativeLiteralPatternParser = try $ withSpanAnn atSpan $ do
  expectedTok (TkVarSym "-")
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkInteger {} -> negLit <$> tokenLiteralExpr tok
      TkFloat {} -> negLit <$> tokenLiteralExpr tok
      _ -> Nothing
  where
    negLit expr =
      case expr of
        HsOverLit _ lit -> NPat noAnn (lA lit) (Just noSyntaxExpr) noSyntaxExpr
        _ -> literalPat expr

-- | 'GHC.Parser.Aihc.Internal.Pattern.varOrConPatternParser'.
--
-- The caller peeked at the token.
varOrConPatternWithToken :: Token -> P LPatPs
varOrConPatternWithToken tok = do
  start <- tokIndex
  name <- withIdentifierName tok (failExpecting "pattern") pure
  takePeeked tok
  next <- peekTokenKind
  let ann = nameSourceSpan name
  case next of
    Just TkSpecialLBrace
      | isConLikeName name -> do
          fields <- recordPatternBracesParser
          recordSpan <- spanFrom start
          pure (atSpan recordSpan (ConPat noExtField (lName name) fields))
    _ ->
      pure $
        atSpan ann $
          if isConLikeName name
            then ConPat noExtField (lName name) (PrefixCon noExtField [])
            else VarPat noExtField (lName name)

-- | 'GHC.Parser.Aihc.Internal.Pattern.recordPatternFieldListParser' in
-- braces.
recordPatternBracesParser :: P (HsConPatDetails GhcPs)
recordPatternBracesParser = do
  expectedTok TkSpecialLBrace
  braced $ do
    (fields, hasWildcard) <- recordFieldsWithWildcardsParser (sepEndBy recordFieldPatternParser (expectedTok TkSpecialComma))
    expectedTok TkSpecialRBrace
    pure (RecCon noAnn (HsRecFields noAnn fields (recordDotDot fields hasWildcard)))

-- | 'GHC.Parser.Aihc.Internal.Pattern.recordFieldPatternParser'. A punned
-- field has the placeholder of GHC's parser.
recordFieldPatternParser :: P (LHsRecField GhcPs LPatPs)
recordFieldPatternParser = do
  field <- recordFieldNameParser
  hasEquals <- optionalTok TkReservedEquals
  if hasEquals
    then do
      pat <- subpatternWithBareViewParser
      pure (lA (HsFieldBind (Just noAnn) (lA (fieldOcc field)) pat False))
    else pure (lA (HsFieldBind (Just noAnn) (lA (fieldOcc field)) (lA (VarPat noExtField (lA punRdrName))) True))

-- | 'GHC.Parser.Aihc.Internal.Pattern.listPatternParser'. GHC's parser makes
-- @[]@ the constructor.
listPatternParser :: P LPatPs
listPatternParser = withSpanAnn atSpan $ do
  expectedTok TkSpecialLBracket
  delimited $ do
    elems <- sepBy subpatternWithBareViewParser (expectedTok TkSpecialComma)
    expectedTok TkSpecialRBracket
    pure $ case elems of
      [] -> ConPat noExtField (lA (getRdrName nilDataCon)) (PrefixCon noExtField [])
      _ -> ListPat noAnn elems

sepBy :: P a -> P sep -> P [a]
sepBy p sep = ((:) <$> p <*> many (sep *> p)) <|> pure []
{-# INLINE sepBy #-}

-- | 'GHC.Parser.Aihc.Internal.Pattern.subpatternWithBareViewParser'.
subpatternWithBareViewParser :: P LPatPs
subpatternWithBareViewParser = do
  mResult <- optional . try $ do
    expr <- exprParser
    next <- peekTokenKind
    case next of
      Just TkReservedRightArrow -> pure (Left expr)
      Just TkSpecialComma -> Right <$> checkPattern expr
      Just TkSpecialRBracket -> Right <$> checkPattern expr
      Just TkSpecialRBrace -> Right <$> checkPattern expr
      Just TkSpecialRParen -> Right <$> checkPattern expr
      Just TkSpecialUnboxedRParen -> Right <$> checkPattern expr
      Just TkReservedPipe -> Right <$> checkPattern expr
      Just TkSpecialSemicolon -> Right <$> checkPattern expr
      Just _ -> failHere
      Nothing -> do
        -- A virtual @;@ can also end an alternative of an or-pattern.
        orPatterns <- isExtensionEnabled OrPatterns
        guardP orPatterns
        lookAhead orPatternSemicolon
        Right <$> checkPattern expr
  case mResult of
    Just (Left expr) -> do
      expectedTok TkReservedRightArrow
      pat <- subpatternWithBareViewParser
      pure (joinSpans expr pat (ViewPat noAnn expr pat))
    Just (Right pat) -> pure pat
    Nothing -> patternParser

-- | 'GHC.Parser.Aihc.Internal.Pattern.parenOrTuplePatternParser', for boxed
-- parentheses. 'unboxedParenPatternParser' is for unboxed parentheses.
parenOrTuplePatternParser :: P LPatPs
parenOrTuplePatternParser = withSpanAnn relocate $ do
  expectedTok TkSpecialLParen
  content <- delimited $ do
    next <- peekTokenKind
    case next of
      Just TkSpecialRParen -> do
        expectedTok TkSpecialRParen
        pure (Right (conPat (getRdrName (tupleDataCon Boxed 0))))
      Just TkSpecialComma -> do
        commas <- some (expectedTok TkSpecialComma)
        expectedTok TkSpecialRParen
        pure (Right (conPat (getRdrName (tupleDataCon Boxed (length commas + 1)))))
      _ -> do
        mView <- viewPatternParser
        maybe tupleOrParenPatternParser (pure . Right) mView
  -- A constructor operator in parentheses can have record braces after the
  -- closing parenthesis. The braces are outside the parentheses, thus the
  -- check is here.
  case content of
    Right pat -> pure pat
    Left (con, inner) -> do
      next <- peekTokenKind
      case next of
        Just TkSpecialLBrace -> do
          fields <- recordPatternBracesParser
          pure (lA (ConPat noExtField con fields))
        _ -> pure inner
  where
    conPat con = lA (ConPat noExtField (lA con) (PrefixCon noExtField []))

    -- A bare operator, as in @(+)@ or @(:+)@, is a variable or a
    -- constructor without parentheses.
    parenOrSymConParser isBareOperator inner =
      case inner of
        L _ VarPat {}
          | isBareOperator -> Right inner
        L _ (ConPat _ con (PrefixCon _ []))
          | isBareOperator -> Left (con, inner)
        _ -> Right (lA (ParPat parAnn inner))

    -- Most patterns in parentheses are not view patterns. Without this
    -- check, the parser would parse each pattern as an expression first.
    viewPatternParser = do
      hasArrow <- tokenAhead (\kind -> if kind == TkReservedRightArrow then Just True else Nothing)
      if hasArrow then optional (try viewPattern) else pure Nothing

    viewPattern = do
      expr <- exprParser <* lookAhead (expectedTok TkReservedRightArrow)
      expectedTok TkReservedRightArrow
      inner <- subpatternWithBareViewParser
      expectedTok TkSpecialRParen
      pure (lA (ParPat parAnn (joinSpans expr inner (ViewPat noAnn expr inner))))

    tupleOrParenPatternParser = do
      (isBareOp, first) <- parenPatElementParser
      hasComma <- optionalTok TkSpecialComma
      if hasComma
        then do
          (_, second) <- parenPatElementParser
          more <- many (expectedTok TkSpecialComma *> (snd <$> parenPatElementParser))
          expectedTok TkSpecialRParen
          pure (Right (lA (TuplePat noAnn (first : second : more) Boxed)))
        else do
          orAlts <- orPatternAltsParser
          expectedTok TkSpecialRParen
          case orAlts of
            _ : _ -> pure (Right (lA (ParPat parAnn (joinSpans first (last orAlts) (OrPat noExtField (first :| orAlts))))))
            [] -> pure (parenOrSymConParser isBareOp first)

    orPatternAltsParser = do
      orPatterns <- isExtensionEnabled OrPatterns
      if orPatterns
        then many (orPatternSemicolon *> (snd <$> parenPatElementParser))
        else pure []

-- | 'GHC.Parser.Aihc.Internal.Pattern.parenOrTuplePatternParser' for @(#@: an
-- unboxed tuple or an unboxed sum.
unboxedParenPatternParser :: P LPatPs
unboxedParenPatternParser = withSpanAnn atSpan $ do
  expectedTok TkSpecialUnboxedLParen
  delimited $ do
    next <- peekTokenKind
    case next of
      Just TkSpecialUnboxedRParen -> do
        expectedTok TkSpecialUnboxedRParen
        pure (ConPat noExtField (lA (getRdrName (tupleDataCon Unboxed 0))) (PrefixCon noExtField []))
      Just TkSpecialComma -> do
        commas <- some (expectedTok TkSpecialComma)
        expectedTok TkSpecialUnboxedRParen
        pure (ConPat noExtField (lA (getRdrName (tupleDataCon Unboxed (length commas + 1)))) (PrefixCon noExtField []))
      Just TkReservedPipe -> do
        expectedTok TkReservedPipe
        leadingBars <- many (expectedTok TkReservedPipe)
        let altIdx = 1 + length leadingBars
        (_, inner) <- parenPatElementParser
        trailingBars <- many (expectedTok TkReservedPipe)
        expectedTok TkSpecialUnboxedRParen
        pure (SumPat noAnn inner (altIdx + 1) (altIdx + 1 + length trailingBars))
      _ -> do
        (_, first) <- parenPatElementParser
        hasComma <- optionalTok TkSpecialComma
        if hasComma
          then do
            (_, second) <- parenPatElementParser
            more <- many (expectedTok TkSpecialComma *> (snd <$> parenPatElementParser))
            expectedTok TkSpecialUnboxedRParen
            pure (TuplePat noAnn (first : second : more) Unboxed)
          else do
            hasPipe <- optionalTok TkReservedPipe
            if hasPipe
              then do
                trailingBars <- many (expectedTok TkReservedPipe)
                expectedTok TkSpecialUnboxedRParen
                pure (SumPat noAnn first 1 (2 + length trailingBars))
              else do
                expectedTok TkSpecialUnboxedRParen
                pure (TuplePat noAnn [first] Unboxed)

-- | The element parser of
-- 'GHC.Parser.Aihc.Internal.Pattern.parenOrTuplePatternParser'. The 'Bool' is
-- 'True' if the element is a bare operator, as in @(+)@.
parenPatElementParser :: P (Bool, LPatPs)
parenPatElementParser = do
  tok <- peekToken
  case lexTokenKind tok of
    TkPrefixBang -> (False,) <$> patternParser
    TkPrefixTilde -> (False,) <$> patternParser
    TkVarSym {} -> operatorOrExprPatternParser
    TkConSym {} -> operatorOrExprPatternParser
    TkQConSym {} -> operatorOrExprPatternParser
    TkReservedColon -> operatorOrExprPatternParser
    TkReservedAt -> operatorOrExprPatternParser
    _ -> do
      isAs <- startsWithAsPattern
      if isAs
        then (False,) <$> patternParser
        else (False,) <$> subpatternWithBareViewParser
  where
    operatorOrExprPatternParser = do
      mNext <- optional . lookAhead . try $ anySingle *> peekToken
      case lexTokenKind <$> mNext of
        Just TkSpecialRParen -> (True,) <$> operatorPatternParser
        Just TkSpecialUnboxedRParen -> (True,) <$> operatorPatternParser
        Just TkSpecialComma -> (True,) <$> operatorPatternParser
        Just TkReservedPipe -> (True,) <$> operatorPatternParser
        Just TkSpecialSemicolon -> (True,) <$> operatorPatternParser
        _ -> (False,) <$> subpatternWithBareViewParser

    operatorPatternParser =
      tokenSatisfy $ \tok ->
        let ann = tokenSpan tok
            var name = Just (atSpan ann (VarPat noExtField (lUName name)))
            con name = Just (atSpan ann (ConPat noExtField (lName name) (PrefixCon noExtField [])))
         in case lexTokenKind tok of
              TkVarSym op -> var (mkUnqualifiedNameAt tok NameVarSym op)
              TkConSym op -> con (mkNameAt tok Nothing NameConSym op)
              TkQConSym modName op -> con (mkNameAt tok (Just modName) NameConSym op)
              TkReservedColon -> con (mkNameAt tok Nothing NameConSym ":")
              TkReservedAt -> var (mkUnqualifiedNameAt tok NameVarSym "@")
              _ -> Nothing

-- | 'GHC.Parser.Aihc.Internal.Common.startsWithAsPattern'.
startsWithAsPattern :: P Bool
startsWithAsPattern = do
  next <- peekTokenKind
  hasAt <- hasReservedAt (if next == Just TkSpecialLParen then 3 else 1)
  if hasAt
    then do
      found <- optional . try . lookAhead $ binderNameParser *> expectedTok TkReservedAt
      pure (found == Just ())
    else pure False

-------------------------------------------------------------------------------
-- Copies of pure helpers and small parsers from
-- "GHC.Parser.Aihc.Internal.Common".

-- | 'GHC.Parser.Aihc.Internal.Common.binderNameParser'.
binderNameParser :: P UnqualifiedName
binderNameParser =
  label "name" $
    identifierUnqualifiedNameParser
      <||> (expectedTok TkSpecialLParen *> delimited (operatorUnqualifiedNameParser <* expectedTok TkSpecialRParen))

identifierUnqualifiedNameParser :: P UnqualifiedName
identifierUnqualifiedNameParser =
  label "name" $ tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkVarId ident -> Just $! mkUnqualifiedNameAt tok NameVarId ident
      TkConId ident -> Just $! mkUnqualifiedNameAt tok NameConId ident
      _ -> Nothing

operatorUnqualifiedNameParser :: P UnqualifiedName
operatorUnqualifiedNameParser =
  label "operator" $ tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkVarSym op -> Just $! mkUnqualifiedNameAt tok NameVarSym op
      TkConSym op -> Just $! mkUnqualifiedNameAt tok NameConSym op
      TkReservedRightArrow -> Just $! mkUnqualifiedNameAt tok NameVarSym "->"
      TkReservedLeftArrow -> Just $! mkUnqualifiedNameAt tok NameVarSym "<-"
      TkReservedDoubleArrow -> Just $! mkUnqualifiedNameAt tok NameVarSym "=>"
      TkReservedEquals -> Just $! mkUnqualifiedNameAt tok NameVarSym "="
      TkReservedPipe -> Just $! mkUnqualifiedNameAt tok NameVarSym "|"
      TkReservedDotDot -> Just $! mkUnqualifiedNameAt tok NameVarSym ".."
      TkReservedDoubleColon -> Just $! mkUnqualifiedNameAt tok NameVarSym "::"
      TkReservedColon -> Just $! mkUnqualifiedNameAt tok NameConSym ":"
      TkReservedAt -> Just $! mkUnqualifiedNameAt tok NameVarSym "@"
      _ -> Nothing

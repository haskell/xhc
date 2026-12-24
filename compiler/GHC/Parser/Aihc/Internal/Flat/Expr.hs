{-# LANGUAGE GHC2021, ImplicitPrelude #-}
-- Vendored from aihc-parser 1d4e4eedbd7a8838efe2141a592fd91cc0e3eb54 (src-flat/Aihc/Parser/Internal/Flat/Expr.hs) by utils/vendor-aihc-parser.sh,
-- and patched for xhc to build GHC's syntax tree (see "GHC.Parser.Aihc.Build").
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : GHC.Parser.Aihc.Internal.Flat.Expr
-- Description : Expressions for the flat parser
--
-- This module is a port of "GHC.Parser.Aihc.Internal.Expr". Each parser has the
-- name of the megaparsec parser that it copies. xhc's copy builds GHC's
-- expressions.
--
-- It also has a port of "GHC.Parser.Aihc.Internal.Cmd", the commands of the
-- arrow notation.
module GHC.Parser.Aihc.Internal.Flat.Expr
  ( exprParser,
    atomExprParser,
    equationRhsParser,
    functionHeadParser,
    typedSignaturePrefixParser,
    startsWithTypeSig,
    typedBindingOrSignatureParser,
    localBindsP,
  )
where

import Control.Monad (when)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import GHC.Builtin.WiredIn.Types (consDataCon, nilDataCon, tupleDataCon, tupleTyCon)
import GHC.Hs
import GHC.LanguageExtensions qualified as LangExt
import GHC.Parser.Aihc.Build
import GHC.Parser.Aihc.Internal.Flat.Common
import {-# SOURCE #-} GHC.Parser.Aihc.Internal.Flat.Decl (declParser)
import GHC.Parser.Aihc.Internal.Flat.Monad
import GHC.Parser.Aihc.Internal.Flat.Pattern (apatParser, binderNameParser, caseAltPatternParser, checkPattern, nPlusKOrPatParser, patParser, patternParser)
import GHC.Parser.Aihc.Internal.Flat.Tokens (Token, lexTokenKind, lexTokenText)
import GHC.Parser.Aihc.Internal.Flat.Type (typeAtomParser, typeParser, typeSignatureParser)
import GHC.Parser.Aihc.Internal.Testing (LexTokenKind (..))
import GHC.Parser.Aihc.Syntax (Extension (..), Pragma (..), PragmaType (..))
import GHC.Types.Name.Occurrence (isVarOcc, mkVarOccFS, occNameFS)
import GHC.Types.Name.Reader (getRdrName, isExact, isRdrDataCon, mkRdrUnqual, rdrNameOcc)
import GHC.Types.SourceText (SourceText (..))
import GHC.Types.SrcLoc (GenLocated (..), SrcSpan, combineSrcSpans, noSrcSpan, unLoc)
import GHC.Utils.Lexeme (isLexVarId)

type LExpr = LHsExpr GhcPs

type LCmd = LHsCmd GhcPs

-- | 'GHC.Parser.Aihc.Internal.Expr.exprParser'.
exprParser :: P LExpr
exprParser = exprParserWithTypeSigParser typeSignatureParser

-- | 'GHC.Parser.Aihc.Internal.Expr.exprParserWithTypeSigParser'.
exprParserWithTypeSigParser :: P (LHsType GhcPs) -> P LExpr
exprParserWithTypeSigParser typeSigParser = do
  base <- exprCoreParserWithoutTypeSig
  mType <- optionalTokThen TkReservedDoubleColon typeSigParser
  pure (maybe base (typeSigExpr base) mType)

typeSigExpr :: LExpr -> LHsType GhcPs -> LExpr
typeSigExpr base ty = joinSpans base ty (ExprWithTySig noAnn base (toSigWcType ty))

-- | 'GHC.Parser.Aihc.Internal.Expr.exprCoreParserWithoutTypeSig'.
exprCoreParserWithoutTypeSig :: P LExpr
exprCoreParserWithoutTypeSig =
  withPragma sccPragma $ \case
    Just label -> sccExpr label <$> exprCoreParserWithoutTypeSig
    Nothing -> exprInfixChainParser lexpParser

-- | 'GHC.Parser.Aihc.Internal.Expr.getSCCPragma': the label of an @SCC@
-- pragma.
sccPragma :: Pragma -> Maybe Text
sccPragma p =
  case pragmaType p of
    PragmaSCC label -> Just label
    _ -> Nothing

-- | An expression with an @SCC@ pragma. aihc-parser keeps the quotes of
-- @{-# SCC "name" #-}@; GHC stores the string's value.
sccExpr :: Text -> LExpr -> LExpr
sccExpr label inner@(L l _) =
  L l (HsPragE noExtField (HsPragSCC noAnn (stringLiteral (sccLabel label))) inner)

-- | 'GHC.Parser.Aihc.Internal.Expr.maybeViewPattern'. In an expression GHC's
-- parser reads @e1 -> e2@ as a function type (see @mkHsArrowPV@ in
-- "GHC.Parser.PostProcess"); 'checkPattern' makes it a view pattern.
maybeViewPattern :: LExpr -> P LExpr
maybeViewPattern lhs = do
  hasArrow <- optionalTok TkReservedRightArrow
  if hasArrow
    then do
      rhs <- texprParser
      pure (joinSpans lhs rhs (HsFunArr noExtField (HsModifiedFunArr noExtField [] (HsStandardArr (EpArrow noAnn))) lhs rhs))
    else pure lhs

-- | 'GHC.Parser.Aihc.Internal.Expr.texprParser'.
texprParser :: P LExpr
texprParser = exprParser >>= maybeViewPattern

-- | 'GHC.Parser.Aihc.Internal.Expr.exprInfixChainParser'.
exprInfixChainParser :: P LExpr -> P LExpr
exprInfixChainParser lexp = do
  lhs <- lexp
  rest <- many infixOperatorAndOperand
  pure (foldInfixL buildInfix lhs rest)
  where
    infixOperatorAndOperand = do
      mKind <- peekTokenKind
      case mKind of
        Just kind
          | startsInfixOperator kind ->
              (,) <$> infixOperatorParser <*> region "after infix operator" lexp
        _ -> failHere
{-# INLINE exprInfixChainParser #-}

buildInfix :: LExpr -> (Name, LExpr) -> LExpr
buildInfix lhs (op, rhs) = joinSpans lhs rhs (OpApp noExtField lhs (operatorExpr op) rhs)

-- | The operator of an infix expression or a section, at the span of its
-- name.
operatorExpr :: Name -> LExpr
operatorExpr name = atSpan (nameSourceSpan name) (varExpr name)

-- | A variable. GHC's parser makes @_@ (and @`_`@) a hole.
varExpr :: Name -> HsExpr GhcPs
varExpr name
  | Nothing <- nameQualifier name, nameText name == "_" = HsHole (HoleVar (lName name))
  | otherwise = HsVar noExtField (lName name)

-- | 'GHC.Parser.Aihc.Internal.Common.infixOperatorParser'.
infixOperatorParser :: P Name
infixOperatorParser =
  label "operator" $
    symbolicOperatorParser <||> backtickIdentifierOperatorParser
  where
    symbolicOperatorParser =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkVarSym op -> Just $! mkNameAt tok Nothing NameVarSym op
          TkConSym op -> Just $! mkNameAt tok Nothing NameConSym op
          TkPrefixPercent -> Just $! mkNameAt tok Nothing NameVarSym "%"
          TkQVarSym modName op -> Just $! mkNameAt tok (Just modName) NameVarSym op
          TkQConSym modName op -> Just $! mkNameAt tok (Just modName) NameConSym op
          TkMinusOperator -> Just $! mkNameAt tok Nothing NameVarSym "-"
          TkReservedColon -> Just $! mkNameAt tok Nothing NameConSym ":"
          _ -> Nothing

    backtickIdentifierOperatorParser =
      expectedTok TkSpecialBacktick *> tokenSatisfy identifierName <* expectedTok TkSpecialBacktick

-- | 'GHC.Parser.Aihc.Internal.Expr.AtomContext'. On the left side of an arrow
-- tail (@-<@ or @-<<@), @proc@ does not start an expression at the level of
-- @lexp@ or of an atom.
data AtomContext
  = NormalExprAtom
  | CmdArrAppLhsAtom
  deriving (Eq)

-- | 'GHC.Parser.Aihc.Internal.Expr.lexpParser'.
lexpParser :: P LExpr
lexpParser = lexpParserWith NormalExprAtom

-- | 'GHC.Parser.Aihc.Internal.Expr.lexpParserWith'.
lexpParserWith :: AtomContext -> P LExpr
lexpParserWith atomContext =
  withPragma sccPragma $ \case
    Just label -> sccExpr label <$> lexpParserWith atomContext
    Nothing -> lexpBaseParser atomContext

lexpBaseParser :: AtomContext -> P LExpr
lexpBaseParser atomContext = do
  tok <- peekTokenOf "expression"
  case lexTokenKind tok of
    kind
      | Just blockParser <- lexpBlockParserForToken atomContext kind -> blockParser
    TkVarSym "-" -> negateOrApp
    TkMinusOperator -> negateOrApp
    TkPrefixMinus -> negateOrApp
    _ -> appExprParserWithToken atomContext tok
  where
    negateOrApp = try negateExprParser <|> appExprParserWith atomContext

-- | 'GHC.Parser.Aihc.Internal.Expr.lexpBlockParser'.
lexpBlockParser :: P LExpr
lexpBlockParser = do
  tok <- peekTokenOf "expression"
  fromMaybe (failExpecting "expression") (lexpBlockParserForToken NormalExprAtom (lexTokenKind tok))

lexpBlockParserForToken :: AtomContext -> LexTokenKind -> Maybe (P LExpr)
lexpBlockParserForToken atomContext kind =
  case kind of
    TkKeywordProc | atomContext == NormalExprAtom -> Just procExprParser
    TkKeywordIf -> Just ifExprParser
    TkKeywordDo -> Just doExprParser
    TkKeywordMdo -> Just mdoExprParser
    TkQualifiedDo {} -> Just qualifiedDoExprParser
    TkQualifiedMdo {} -> Just qualifiedMdoExprParser
    TkKeywordCase -> Just caseExprParser
    TkKeywordLet -> Just letExprParser
    TkReservedBackslash -> Just lambdaExprParser
    _ -> Nothing

-- | 'Data.List.NonEmpty.some1'.
some1 :: P a -> P (NonEmpty a)
some1 p = (:|) <$> p <*> many p
{-# INLINE some1 #-}

-- | 'GHC.Parser.Aihc.Internal.Expr.ifExprParser'.
ifExprParser :: P LExpr
ifExprParser = do
  ifKeyword
  -- The layout algorithm opens a multi-way if block only when @|@ comes
  -- directly after @if@. A pragma between them stops this.
  next <- peekRawTokenKind
  case next of
    Just TkReservedPipe -> multiWayIfExprParser
    _ -> do
      visible <- peekTokenKind
      case visible of
        Just TkSpecialLBrace -> bracedMultiWayIfExprParser
        _ -> classicIfExprParser

-- | 'GHC.Parser.Aihc.Internal.Expr.multiWayIfExprParser' with explicit braces.
-- The span starts at the @{@ token.
--
-- The layout algorithm sees no @|@ after @if@, thus it counts the @if@ as a
-- classic @if@ in the nearest block that a @do@ after @then@ or @else@
-- opened. No @else@ comes to stop the count. This parser does not follow
-- that count. The count has an effect only on a @then@ or @else@ at the
-- indentation of the block: with the count, the layout algorithm puts a
-- virtual @;@ before the token, not a virtual @}@. The block ends at that
-- token in the two cases, because no statement starts with it. A classic
-- @if@ in the block takes the token after a virtual @;@, but this parser
-- counts such an @if@.
bracedMultiWayIfExprParser :: P LExpr
bracedMultiWayIfExprParser =
  withSpanAnn atSpan $ do
    expectedTok TkSpecialLBrace
    alts <- braced (some1 multiWayIfAlternative <* expectedTok TkSpecialRBrace)
    pure (HsMultiIf noAnn alts)

-- | 'GHC.Parser.Aihc.Internal.Expr.multiWayIfExprParser'.
--
-- Call it after @if@, when the next token is @|@. The span starts at
-- @if@: the megaparsec parser takes a virtual @{@ first, and the span of the
-- virtual @{@ is that of the @if@ token.
multiWayIfExprParser :: P LExpr
multiWayIfExprParser = do
  i <- tokIndex
  alts <- multiWayIfBlock (some1 multiWayIfAlternative)
  span' <- spanFrom (i - 1)
  pure (atSpan span' (HsMultiIf noAnn alts))

-- | 'GHC.Parser.Aihc.Internal.Expr.multiWayIfAlternative'. See
-- 'guardedRhsParser' for the guards.
multiWayIfAlternative :: P (LGRHS GhcPs LExpr)
multiWayIfAlternative = withSpanAnn atSpan $ do
  expectedTok TkReservedPipe
  first <- guardQualifierParser RhsArrowCase
  rest <- many (expectedTok TkSpecialComma *> guardQualifierParser RhsArrowCase)
  expectedTok TkReservedRightArrow
  GRHS noAnn (first : rest) <$> exprParser

-- | 'GHC.Parser.Aihc.Internal.Expr.classicIfExprParser'. The span starts after
-- @if@, as in the megaparsec parser.
classicIfExprParser :: P LExpr
classicIfExprParser = withSpanAnn atSpan $ do
  (cond, yes) <- withClassicIf $ do
    cond <- exprParser
    skipSemicolons
    expectedTok TkKeywordThen
    yes <- exprParser
    skipSemicolons
    expectedTok TkKeywordElse
    pure (cond, yes)
  HsIf noAnn cond yes <$> exprParser

-- | 'GHC.Parser.Aihc.Internal.Expr.caseExprParser'.
caseExprParser :: P LExpr
caseExprParser = withSpanAnn atSpan $ do
  expectedTok TkKeywordCase
  scrutinee <- region "while parsing case expression" exprParser
  expectedTok TkKeywordOf
  HsCase noAnn scrutinee . matchGroup <$> bracedSemiSep BlockCaseAlts (caseAltParser CaseAlt)

-- | 'GHC.Parser.Aihc.Internal.Expr.lambdaExprParser'. The token after the
-- backslash selects the form. The megaparsec parser tries the forms in
-- sequence, but each form fails without consuming a token unless its first
-- token is there.
lambdaExprParser :: P LExpr
lambdaExprParser = withSpanAnn atSpan $ do
  expectedTok TkReservedBackslash
  -- The layout algorithm opens a block of alternatives only when @case@ or
  -- @cases@ comes directly after the backslash. After a pragma, the
  -- alternatives must be in braces.
  rawNext <- peekRawTokenKind
  let afterPragma = case rawNext of
        Just (TkPragma _) -> True
        _ -> False
      alternatives :: P a -> P [a]
      alternatives item = do
        when afterPragma $ nextTokenIs TkSpecialLBrace >>= guardP
        bracedSemiSep BlockCaseAlts item
  next <- peekTokenKind
  case next of
    Just TkKeywordCase -> do
      expectedTok TkKeywordCase
      HsLam noAnn LamCase . matchGroup <$> alternatives (caseAltParser (LamAlt LamCase))
    Just (TkVarId "cases") -> do
      lambdaCaseEnabled <- isExtensionEnabled LambdaCase
      if lambdaCaseEnabled
        then do
          expectedTok (TkVarId "cases")
          HsLam noAnn LamCases . matchGroup <$> alternatives (lambdaCaseAltParser (LamAlt LamCases))
        else lambdaPatsParser
    _ -> lambdaPatsParser
  where
    lambdaPatsParser = do
      pats <- some apatParser
      expectedTok TkReservedRightArrow
      body <- region "while parsing lambda body" exprParser
      pure (HsLam noAnn LamSingle (matchGroup [lA (Match noExtField (LamAlt LamSingle) (lA pats) (plainGRHSs body noWhere))]))

-- | No @where@ clause.
noWhere :: LHsLocalBinds GhcPs
noWhere = lA (EmptyLocalBinds noExtField)

-- | 'GHC.Parser.Aihc.Internal.Expr.lambdaCaseAltParser'.
lambdaCaseAltParser :: HsMatchContext (LIdP GhcPs) -> P (LMatch GhcPs LExpr)
lambdaCaseAltParser context = label "case alternative" $ withSpanAnn atSpan $ do
  pats <- many apatParser
  Match noExtField context (lA pats) <$> rhsParser

-- | 'GHC.Parser.Aihc.Internal.Expr.caseAltParser'.
caseAltParser :: HsMatchContext (LIdP GhcPs) -> P (LMatch GhcPs LExpr)
caseAltParser context = label "case alternative" $ withSpanAnn atSpan $ do
  pat <- caseAltPatternParser
  Match noExtField context (lA [pat]) <$> rhsParser

-- | 'GHC.Parser.Aihc.Internal.Expr.rhsParser': the right-hand side of a case
-- alternative.
rhsParser :: P (GRHSs GhcPs LExpr)
rhsParser = rhsParserWithArrow RhsArrowCase

-- | 'GHC.Parser.Aihc.Internal.Expr.equationRhsParser'.
equationRhsParser :: P (GRHSs GhcPs LExpr)
equationRhsParser = rhsParserWithArrow RhsArrowEquation

data RhsArrowKind = RhsArrowCase | RhsArrowEquation

rhsStart :: RhsArrowKind -> Text
rhsStart RhsArrowCase = "'->' or '|'"
rhsStart RhsArrowEquation = "'=' or '|'"

rhsContext :: RhsArrowKind -> Text
rhsContext RhsArrowCase = "while parsing case alternative right-hand side"
rhsContext RhsArrowEquation = "while parsing equation right-hand side"

rhsArrowTok :: RhsArrowKind -> P ()
rhsArrowTok RhsArrowCase = expectedTok TkReservedRightArrow
rhsArrowTok RhsArrowEquation = expectedTok TkReservedEquals

-- | 'GHC.Parser.Aihc.Internal.Expr.rhsParserWithBodyParser'.
rhsParserWithArrow :: RhsArrowKind -> P (GRHSs GhcPs LExpr)
rhsParserWithArrow arrowKind = rhsParserWithBodyParser arrowKind exprParser

-- | 'GHC.Parser.Aihc.Internal.Expr.rhsParserWithBodyParser'.
{-# INLINE rhsParserWithBodyParser #-}
rhsParserWithBodyParser ::
  (Anno (GRHS GhcPs (LocatedA (body GhcPs))) ~ EpAnnCO) =>
  RhsArrowKind ->
  P (LocatedA (body GhcPs)) ->
  P (GRHSs GhcPs (LocatedA (body GhcPs)))
rhsParserWithBodyParser arrowKind bodyParser = do
  tok <- peekTokenOf (rhsStart arrowKind)
  case (lexTokenKind tok, arrowKind) of
    (TkReservedPipe, _) -> guardedRhssParser arrowKind bodyParser
    (TkReservedRightArrow, RhsArrowCase) -> unguardedRhsParser arrowKind bodyParser
    (TkReservedEquals, RhsArrowEquation) -> unguardedRhsParser arrowKind bodyParser
    _ -> failExpecting (rhsStart arrowKind)

{-# INLINE unguardedRhsParser #-}
unguardedRhsParser ::
  (Anno (GRHS GhcPs (LocatedA (body GhcPs))) ~ EpAnnCO) =>
  RhsArrowKind ->
  P (LocatedA (body GhcPs)) ->
  P (GRHSs GhcPs (LocatedA (body GhcPs)))
unguardedRhsParser arrowKind bodyParser = do
  rhsArrowTok arrowKind
  body <- region (rhsContext arrowKind) bodyParser
  whereDecls <- optional whereClauseParser
  plainGRHSs body <$> whereBindsP whereDecls

{-# INLINE guardedRhssParser #-}
guardedRhssParser ::
  (Anno (GRHS GhcPs (LocatedA (body GhcPs))) ~ EpAnnCO) =>
  RhsArrowKind ->
  P (LocatedA (body GhcPs)) ->
  P (GRHSs GhcPs (LocatedA (body GhcPs)))
guardedRhssParser arrowKind bodyParser = do
  grhss <- some1 (guardedRhsParser arrowKind bodyParser)
  whereDecls <- optional whereClauseParser
  GRHSs emptyComments grhss <$> whereBindsP whereDecls

-- | 'GHC.Parser.Aihc.Internal.Expr.guardedRhsParserWithBodyParser'.
--
-- The megaparsec parser separates the guards with 'layoutSepBy1'. Its
-- fallback closes an implicit layout block and tries the comma again. That
-- second try always fails, because the virtual @}@ comes before the comma.
-- Thus a plain list of guards gives the same result.
{-# INLINE guardedRhsParser #-}
guardedRhsParser ::
  (Anno (GRHS GhcPs (LocatedA (body GhcPs))) ~ EpAnnCO) =>
  RhsArrowKind ->
  P (LocatedA (body GhcPs)) ->
  P (LGRHS GhcPs (LocatedA (body GhcPs)))
guardedRhsParser arrowKind bodyParser = withSpanAnn atSpan $ do
  expectedTok TkReservedPipe
  first <- guardQualifierParser arrowKind
  rest <- many (expectedTok TkSpecialComma *> guardQualifierParser arrowKind)
  rhsArrowTok arrowKind
  GRHS noAnn (first : rest) <$> region (rhsContext arrowKind) bodyParser

-- | 'GHC.Parser.Aihc.Internal.Expr.guardQualifierParser'.
guardQualifierParser :: RhsArrowKind -> P (GuardLStmt GhcPs)
guardQualifierParser arrowKind = do
  tok <- peekTokenOf "expression"
  case lexTokenKind tok of
    TkKeywordLet -> try guardLetParser <|> guardBindOrExprParser arrowKind
    _ -> guardBindOrExprParser arrowKind

-- | 'GHC.Parser.Aihc.Internal.Expr.guardBindOrExprParser'.
guardBindOrExprParser :: RhsArrowKind -> P (GuardLStmt GhcPs)
guardBindOrExprParser arrowKind =
  withSpanAnn atSpan $
    exprOrPatternBindParser (guardExprParser arrowKind) exprParser (BindStmt noAnn) bodyStmt

bodyStmt :: LocatedA (body GhcPs) -> StmtLR GhcPs GhcPs (LocatedA (body GhcPs))
bodyStmt body = BodyStmt noExtField body noSyntaxExpr noSyntaxExpr

-- | 'GHC.Parser.Aihc.Internal.Expr.guardExprParser'. An equation guard can
-- have a type signature, a case guard cannot.
guardExprParser :: RhsArrowKind -> P LExpr
guardExprParser RhsArrowEquation = exprParserWithTypeSigParser typeParser
guardExprParser RhsArrowCase = exprCoreParserWithoutTypeSig

-- | 'GHC.Parser.Aihc.Internal.Expr.guardLetParser'.
guardLetParser :: P (GuardLStmt GhcPs)
guardLetParser = withSpanAnn atSpan $ LetStmt noAnn <$> (parseLetDeclsStmtParser >>= localBindsP)

-- | 'GHC.Parser.Aihc.Internal.Expr.letExprParser'.
letExprParser :: P LExpr
letExprParser = withSpanAnn atSpan $ do
  decls <- parseLetDeclsParser
  expectedTok TkKeywordIn
  body <- exprParser
  binds <- localBindsP decls
  pure (HsLet noAnn binds body)

-- | A @let@ or @where@ binding group. A failure is unsupported syntax.
localBindsP :: [PDecl] -> P (LHsLocalBinds GhcPs)
localBindsP decls = either unsupported pure (localBinds decls)

-- | The binding group of an optional @where@ clause.
whereBindsP :: Maybe [PDecl] -> P (LHsLocalBinds GhcPs)
whereBindsP decls = either unsupported pure (whereBinds decls)

-- | 'GHC.Parser.Aihc.Internal.Expr.parseLetDeclsParser'.
parseLetDeclsParser :: P [PDecl]
parseLetDeclsParser = expectedTok TkKeywordLet *> bracedDeclsMaybeEmpty

-- | 'GHC.Parser.Aihc.Internal.Expr.parseLetDeclsStmtParser'.
parseLetDeclsStmtParser :: P [PDecl]
parseLetDeclsStmtParser = do
  decls <- parseLetDeclsParser
  next <- peekTokenKind
  case next of
    Just TkKeywordIn -> failHere
    _ -> pure decls

-- | 'GHC.Parser.Aihc.Internal.Expr.bracedDeclsMaybeEmpty'.
bracedDeclsMaybeEmpty :: P [PDecl]
bracedDeclsMaybeEmpty = bracedSemiSep BlockStrict localDeclsParser

-- | 'GHC.Parser.Aihc.Internal.Expr.whereClauseParser'.
whereClauseParser :: P [PDecl]
whereClauseParser = do
  expectedTok TkKeywordWhere
  bracedDeclsMaybeEmpty

-- | 'GHC.Parser.Aihc.Internal.Expr.localDeclsParser'.
localDeclsParser :: P PDecl
localDeclsParser = do
  typeSigPrefix <- startsWithTypeSig
  pragmaDeclParser
    <|> implicitParamDeclParser
    <|> (PDecl . fmap (SigD noExtField) <$> fixityDeclParser)
    <|> (if typeSigPrefix then localTypeSigDeclsParser else failHere)
    <|> localFunctionDeclParser
    <|> localPatternDeclParser

-- | 'GHC.Parser.Aihc.Internal.Expr.implicitParamDeclParser'.
implicitParamDeclParser :: P PDecl
implicitParamDeclParser = withSpan $ do
  name <- tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkImplicitParam ident -> Just ident
      _ -> Nothing
  expectedTok TkReservedEquals
  rhsExpr <- exprParser
  whereDecls <- optional whereClauseParser
  pure (\sp -> PDeclImplicitParam sp name rhsExpr (isJust whereDecls))

-- | 'GHC.Parser.Aihc.Internal.Expr.localTypeSigDeclsParser'.
localTypeSigDeclsParser :: P PDecl
localTypeSigDeclsParser =
  withSpanAnn (\sp decl -> PDecl (atSpan sp decl)) $
    typedBindingOrSignatureParser typeParser

-- | 'GHC.Parser.Aihc.Internal.Common.startsWithTypeSig': does the input start
-- with @name1, name2, ... ::@?
--
-- The megaparsec parser also tries an operator in parentheses with a
-- smaller set of operators. That branch can never run, because the first
-- branch consumes the parenthesis.
startsWithTypeSig :: P Bool
startsWithTypeSig = do
  found <- optional . try . lookAhead $ do
    _ <- binderNameParser `sepBy1` expectedTok TkSpecialComma
    expectedTok TkReservedDoubleColon
  pure (isJust found)

-- | 'GHC.Parser.Aihc.Internal.Common.typedSignaturePrefixParser'.
typedSignaturePrefixParser :: P (LHsType GhcPs) -> P ([UnqualifiedName], LHsType GhcPs)
typedSignaturePrefixParser typeSigParser = do
  names <- binderNameParser `sepBy1` expectedTok TkSpecialComma
  expectedTok TkReservedDoubleColon
  ty <- typeSigParser
  pure (names, ty)

-- | 'GHC.Parser.Aihc.Internal.Common.typedBindingOrSignatureParser' with the
-- binding of 'GHC.Parser.Aihc.Internal.Expr.localTypeSigDeclsParser' and
-- 'GHC.Parser.Aihc.Internal.Decl.typeSigOrPatternTypeSigDeclParser'. The two
-- bindings are the same.
typedBindingOrSignatureParser :: P (LHsType GhcPs) -> P (HsDecl GhcPs)
typedBindingOrSignatureParser typeSigParser = do
  (names, ty) <- typedSignaturePrefixParser typeSigParser
  nextKind <- peekTokenKind
  if nextKind == Just TkReservedEquals || nextKind == Just TkReservedPipe
    then case names of
      [name] -> do
        let var = atSpan (unqualifiedNameSourceSpan name) (VarPat noExtField (lUName name))
            pat = joinSpans var ty (SigPat noAnn var (HsPS noAnn ty))
        ValD noExtField . patternBind [] pat <$> equationRhsParser
      _ -> failHere
    else pure (SigD noExtField (TypeSig noAnn [] (map lUName names) (toSigWcType ty)))

-- | 'GHC.Parser.Aihc.Internal.Expr.localFunctionDeclParser'.
localFunctionDeclParser :: P PDecl
localFunctionDeclParser = withSpan $ do
  (fixity, name, pats) <- try $ do
    headParts <- functionHeadParser
    _ <- lookAhead (expectedTok TkReservedEquals <|> expectedTok TkReservedPipe)
    pure headParts
  rhs <- equationRhsParser
  pure (\span' -> PDecl (atSpan span' (ValD noExtField (functionBind span' fixity name pats rhs))))

-- | 'GHC.Parser.Aihc.Internal.Expr.localPatternDeclParser'.
localPatternDeclParser :: P PDecl
localPatternDeclParser = withSpanAnn (\sp decl -> PDecl (atSpan sp decl)) $ do
  linearEnabled <- isExtensionEnabled LinearTypes
  mults <-
    if linearEnabled
      then try localMultiplicityTagParser <|> pure []
      else pure []
  pat <- patternParser
  ValD noExtField . patternBind mults pat <$> equationRhsParser

-- | 'GHC.Parser.Aihc.Internal.Expr.localMultiplicityTagParser'.
localMultiplicityTagParser :: P [LHsModifier GhcPs]
localMultiplicityTagParser = do
  expectedTok TkPrefixPercent
  kind <- peekTokenKind
  case kind of
    Just (TkInteger 1 _) -> [linearModifier] <$ anySingle
    _ -> (\ty -> [modifier ty]) <$> typeAtomParser

-- | 'GHC.Parser.Aihc.Internal.Common.functionHeadParserWith' with 'patParser'
-- and 'apatParser'.
functionHeadParser :: P (LexicalFixity, UnqualifiedName, [LPat GhcPs])
functionHeadParser = do
  (firstKind, secondKind) <- lookAhead peekTwoTokenKinds
  case firstKind of
    TkVarId {}
      | startsPrefixHead secondKind -> prefixHeadParser
      | otherwise -> try infixHeadParser <|> prefixHeadParser
    TkSpecialLParen ->
      try parenthesizedInfixHeadParser
        <|> try infixHeadParser
        <|> prefixHeadParser
    _ -> infixHeadParser
  where
    startsPrefixHead kind =
      case kind of
        TkVarId {} -> True
        TkConId {} -> True
        TkQConId {} -> True
        TkInteger {} -> True
        TkFloat {} -> True
        TkChar {} -> True
        TkCharHash {} -> True
        TkString {} -> True
        TkStringHash {} -> True
        TkSpecialLParen -> True
        TkSpecialUnboxedLParen -> True
        TkSpecialLBracket -> True
        TkKeywordUnderscore -> True
        TkPrefixBang -> True
        TkPrefixTilde -> True
        TkPrefixMinus -> True
        TkQuasiQuote {} -> True
        TkTypeApp -> True
        TkReservedEquals -> True
        TkReservedPipe -> True
        _ -> False

    prefixHeadParser = do
      name <- functionBinderNameParser
      pats <- many apatParser
      pure (Prefix, name, pats)

    infixHeadParser = do
      lhsPat <- patParser
      op <- infixOperatorNameParser
      rhsPat <- patParser
      pure (Infix, op, [lhsPat, rhsPat])

    parenthesizedInfixHeadParser = do
      expectedTok TkSpecialLParen
      (lhsPat, op, rhsPat) <- delimited $ do
        lhsPat <- patParser
        op <- infixOperatorNameParser
        rhsPat <- patParser
        expectedTok TkSpecialRParen
        pure (lhsPat, op, rhsPat)
      tailPats <- many apatParser
      nPlusK <- isExtensionEnabled NPlusKPatterns
      guardP (not (nPlusK && null tailPats && isNPlusKHead lhsPat op))
      pure (Infix, op, [lhsPat, rhsPat] <> tailPats)

    isNPlusKHead lhsPat op =
      unqualifiedNameType op == NameVarSym
        && unqualifiedNameText op == "+"
        && case lhsPat of
          L _ (VarPat _ (L _ var)) -> isVarOcc (rdrNameOcc var) && isLexVarId (occNameFS (rdrNameOcc var))
          _ -> False

-- | 'GHC.Parser.Aihc.Internal.Common.functionBinderNameParser'.
functionBinderNameParser :: P UnqualifiedName
functionBinderNameParser =
  label "function name" $
    variableIdentifierParser
      <||> (expectedTok TkSpecialLParen *> delimited (variableOperatorParser <* expectedTok TkSpecialRParen))
  where
    variableIdentifierParser =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkVarId ident -> Just $! mkUnqualifiedNameAt tok NameVarId ident
          _ -> Nothing
    variableOperatorParser =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkVarSym ident -> Just $! mkUnqualifiedNameAt tok NameVarSym ident
          TkReservedAt -> Just $! mkUnqualifiedNameAt tok NameVarSym "@"
          _ -> Nothing

-- | 'GHC.Parser.Aihc.Internal.Common.infixOperatorNameParser'.
infixOperatorNameParser :: P UnqualifiedName
infixOperatorNameParser =
  label "operator" $
    symbolicOperatorParser <||> backtickIdentifierParser
  where
    symbolicOperatorParser =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkVarSym op -> Just $! mkUnqualifiedNameAt tok NameVarSym op
          _ -> Nothing
    backtickIdentifierParser = do
      expectedTok TkSpecialBacktick
      op <-
        tokenSatisfy $ \tok ->
          case lexTokenKind tok of
            TkVarId name -> Just $! mkUnqualifiedNameAt tok NameVarId name
            _ -> Nothing
      expectedTok TkSpecialBacktick
      pure op

-- | The kind of block of a @do@: a @do@ after @then@ or @else@ is special in
-- the layout algorithm.
doBlockKind :: Maybe LexTokenKind -> BlockKind
doBlockKind prev =
  case prev of
    Just TkKeywordThen -> BlockThenElseDo
    Just TkKeywordElse -> BlockThenElseDo
    _ -> BlockOrdinary

-- | 'GHC.Parser.Aihc.Internal.Expr.doExprParser'. GHC's parser keeps the last
-- statement a 'BodyStmt'.
doExprParser :: P LExpr
doExprParser = withSpanAnn atSpan $ do
  prev <- prevTokenKind
  expectedTok TkKeywordDo
  stmts <- bracedSemiSep1 (doBlockKind prev) doStmtParser
  pure (HsDo noAnn (DoExpr Nothing) (lA stmts))

-- | 'GHC.Parser.Aihc.Internal.Expr.mdoExprParser'.
mdoExprParser :: P LExpr
mdoExprParser = withSpanAnn atSpan $ do
  expectedTok TkKeywordMdo
  stmts <- bracedSemiSep1 BlockOrdinary doStmtParser
  pure (HsDo noAnn (MDoExpr Nothing) (lA stmts))

-- | 'GHC.Parser.Aihc.Internal.Expr.qualifiedDoExprParser'.
qualifiedDoExprParser :: P LExpr
qualifiedDoExprParser = withSpanAnn atSpan $ do
  prev <- prevTokenKind
  modName <- tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkQualifiedDo m -> Just m
      _ -> Nothing
  stmts <- bracedSemiSep1 (doBlockKind prev) doStmtParser
  pure (HsDo noAnn (DoExpr (Just (hsModName modName))) (lA stmts))

-- | 'GHC.Parser.Aihc.Internal.Expr.qualifiedMdoExprParser'.
qualifiedMdoExprParser :: P LExpr
qualifiedMdoExprParser = withSpanAnn atSpan $ do
  modName <- tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkQualifiedMdo m -> Just m
      _ -> Nothing
  stmts <- bracedSemiSep1 BlockOrdinary doStmtParser
  pure (HsDo noAnn (MDoExpr (Just (hsModName modName))) (lA stmts))

-- | 'GHC.Parser.Aihc.Internal.Expr.procExprParser'.
procExprParser :: P LExpr
procExprParser = withSpanAnn atSpan $ do
  expectedTok TkKeywordProc
  pat <- apatParser
  expectedTok TkReservedRightArrow
  cmd <- cmdParser
  pure (HsProc noAnn pat (lA (HsCmdTop noExtField cmd)))

-------------------------------------------------------------------------------
-- Arrow commands

-- | 'GHC.Parser.Aihc.Internal.Cmd.cmdParser'.
cmdParser :: P LCmd
cmdParser = label "command" $
  do
    tok <- peekToken
    case lexTokenKind tok of
      TkKeywordDo -> cmd0Parser
      TkKeywordIf -> cmd0Parser
      TkKeywordCase -> cmd0Parser
      TkKeywordLet -> cmd0Parser
      TkReservedBackslash -> cmd0Parser
      TkBananaOpen -> cmd0Parser
      TkSpecialLParen -> try cmd0Parser <|> cmdArrAppParser
      _ -> try cmdArrAppParser <|> cmd0Parser

-- | A command as the operand of a command form.
cmdTop :: LCmd -> LHsCmdTop GhcPs
cmdTop cmd = lA (HsCmdTop noExtField cmd)

cmd0Parser :: P LCmd
cmd0Parser = do
  lhs <- cmd10Parser
  rest <- many ((,) <$> infixOperatorParser <*> cmd10Parser)
  pure (foldl (\l (op, r) -> joinSpans l r (HsCmdArrForm noAnn (operatorExpr op) Infix [cmdTop l, cmdTop r])) lhs rest)

cmd10Parser :: P LCmd
cmd10Parser = do
  tok <- peekToken
  case lexTokenKind tok of
    TkKeywordDo -> cmdDoParser
    TkKeywordIf -> cmdIfParser
    TkKeywordCase -> cmdCaseParser
    TkKeywordLet -> cmdLetParser
    TkReservedBackslash -> cmdLamParser
    _ -> cmdFcmdParser

-- | An arrow application @f -< x@.
arrApp :: LExpr -> (HsArrAppType, LExpr) -> LCmd
arrApp expr (appType, rhs) =
  joinSpans expr rhs (HsCmdArrApp (NormalSyntax, EpaSpan noSrcSpan) expr rhs appType True)

cmdArrAppParser :: P LCmd
cmdArrAppParser = do
  expr <- exprInfixChainParser (lexpParserWith CmdArrAppLhsAtom)
  arrApp expr <$> cmdArrTailParser

cmdFcmdParser :: P LCmd
cmdFcmdParser = do
  headCmd <- cmdAtomParser
  args <- many atomExprParser
  pure (foldl (\f a -> joinSpans f a (HsCmdApp noExtField f a)) headCmd args)

-- | @(cmd)@ or @(| aexp acmd ... acmd |)@.
cmdAtomParser :: P LCmd
cmdAtomParser = do
  tok <- peekToken
  case lexTokenKind tok of
    TkBananaOpen -> cmdArrFormParser
    _ -> cmdParenParser

-- | 'GHC.Parser.Aihc.Internal.Cmd.cmdArrFormParser'. The layout algorithm does
-- not count the banana brackets as delimiters.
cmdArrFormParser :: P LCmd
cmdArrFormParser = withSpanAnn atSpan $ do
  expectedTok TkBananaOpen
  op <- atomOrRecordExprParser
  args <- many cmdAtomParser
  expectedTok TkBananaClose
  pure (HsCmdArrForm noAnn op Prefix (map cmdTop args))

cmdArrTailParser :: P (HsArrAppType, LExpr)
cmdArrTailParser = do
  appType <- tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkArrowTail -> Just HsFirstOrderApp
      TkDoubleArrowTail -> Just HsHigherOrderApp
      _ -> Nothing
  rhs <- exprParser
  pure (appType, rhs)

cmdDoParser :: P LCmd
cmdDoParser = withSpanAnn atSpan $ do
  prev <- prevTokenKind
  expectedTok TkKeywordDo
  HsCmdDo noAnn . lA <$> bracedSemiSep1 (doBlockKind prev) cmdStmtParser

-- | 'GHC.Parser.Aihc.Internal.Cmd.cmdIfParser'. The span starts at @if@. The
-- layout algorithm counts the @if@ as a classic @if@.
cmdIfParser :: P LCmd
cmdIfParser = withSpanAnn atSpan $ do
  ifKeyword
  (cond, yes) <- withClassicIf $ do
    cond <- exprParser
    skipSemicolons
    expectedTok TkKeywordThen
    yes <- cmdParser
    skipSemicolons
    expectedTok TkKeywordElse
    pure (cond, yes)
  HsCmdIf noAnn noSyntaxExpr cond yes <$> cmdParser

cmdCaseParser :: P LCmd
cmdCaseParser = withSpanAnn atSpan $ do
  expectedTok TkKeywordCase
  scrut <- exprParser
  expectedTok TkKeywordOf
  HsCmdCase noAnn scrut . matchGroup <$> bracedSemiSep1 BlockCaseAlts cmdCaseAltParser

cmdCaseAltParser :: P (LMatch GhcPs LCmd)
cmdCaseAltParser = withSpanAnn atSpan $ do
  pat <- caseAltPatternParser
  Match noExtField CaseAlt (lA [pat]) <$> rhsParserWithBodyParser RhsArrowCase cmdParser

cmdLetParser :: P LCmd
cmdLetParser = withSpanAnn atSpan $ do
  decls <- parseLetDeclsParser
  expectedTok TkKeywordIn
  body <- cmdParser
  binds <- localBindsP decls
  pure (HsCmdLet noAnn binds body)

cmdLamParser :: P LCmd
cmdLamParser = withSpanAnn atSpan $ do
  expectedTok TkReservedBackslash
  pats <- some apatParser
  expectedTok TkReservedRightArrow
  body <- cmdParser
  pure (HsCmdLam noAnn LamSingle (matchGroup [lA (Match noExtField (LamAlt LamSingle) (lA pats) (plainGRHSs body noWhere))]))

cmdParenParser :: P LCmd
cmdParenParser = withSpanAnn atSpan (HsCmdPar parAnn <$> parens cmdParser)

-- | 'GHC.Parser.Aihc.Internal.Cmd.cmdStmtParser'.
cmdStmtParser :: P (CmdLStmt GhcPs)
cmdStmtParser = label "statement" $
  do
    tok <- peekToken
    case lexTokenKind tok of
      TkKeywordLet -> try cmdLetStmtParser <|> cmdBodyStmtParser
      TkKeywordRec -> cmdRecStmtParser
      TkKeywordDo -> cmdBodyStmtParser
      TkKeywordIf -> cmdBodyStmtParser
      TkKeywordCase -> cmdBodyStmtParser
      TkReservedBackslash -> cmdBodyStmtParser
      TkBananaOpen -> cmdBodyStmtParser
      TkSpecialLParen -> try cmdBodyStmtParser <|> try cmdBindOrBodyStmtParser <|> cmdBindStmtParser
      _ -> do
        isPatternBind <- startsWithPatternBind
        if isPatternBind
          then cmdBindStmtParser
          else cmdBindOrBodyStmtParser
  where
    startsWithPatternBind = do
      found <- optional (try (lookAhead (patternParser *> expectedTok TkReservedLeftArrow)))
      pure (isJust found)

-- | 'GHC.Parser.Aihc.Internal.Cmd.cmdBindOrBodyStmtParser'.
cmdBindOrBodyStmtParser :: P (CmdLStmt GhcPs)
cmdBindOrBodyStmtParser = withSpanAnn atSpan $ do
  expr <- exprParser
  hasArrow <- optionalTok TkReservedLeftArrow
  if hasArrow
    then BindStmt noAnn <$> checkPattern expr <*> cmdParser
    else do
      mArrTail <- optional cmdArrTailParser
      case mArrTail of
        Just arrTail -> pure (bodyStmt (arrApp expr arrTail))
        Nothing -> failHere

cmdBindStmtParser :: P (CmdLStmt GhcPs)
cmdBindStmtParser = withSpanAnn atSpan $ do
  pat <- patternParser
  expectedTok TkReservedLeftArrow
  BindStmt noAnn pat <$> cmdParser

cmdBodyStmtParser :: P (CmdLStmt GhcPs)
cmdBodyStmtParser = withSpanAnn atSpan (bodyStmt <$> cmdParser)

cmdLetStmtParser :: P (CmdLStmt GhcPs)
cmdLetStmtParser = withSpanAnn atSpan (LetStmt noAnn <$> (parseLetDeclsStmtParser >>= localBindsP))

cmdRecStmtParser :: P (CmdLStmt GhcPs)
cmdRecStmtParser = withSpanAnn atSpan $ do
  expectedTok TkKeywordRec
  recStmt <$> bracedSemiSep1 BlockOrdinary cmdStmtParser

recStmt :: [LStmt GhcPs (LocatedA (body GhcPs))] -> StmtLR GhcPs GhcPs (LocatedA (body GhcPs))
recStmt stmts = RecStmt noAnn (lA stmts) [] [] noSyntaxExpr noSyntaxExpr noSyntaxExpr

-- | 'GHC.Parser.Aihc.Internal.Expr.doStmtParser'.
doStmtParser :: P (ExprLStmt GhcPs)
doStmtParser =
  do
    tok <- peekTokenOf "statement"
    case lexTokenKind tok of
      TkKeywordLet -> try doLetStmtParser <|> doBindOrExprStmtParser
      TkKeywordRec -> doRecStmtParser
      _ -> doBindOrExprStmtParser

-- | 'GHC.Parser.Aihc.Internal.Expr.doRecStmtParser'.
doRecStmtParser :: P (ExprLStmt GhcPs)
doRecStmtParser = withSpanAnn atSpan $ do
  expectedTok TkKeywordRec
  recStmt <$> bracedSemiSep1 BlockOrdinary doStmtParser

-- | 'GHC.Parser.Aihc.Internal.Expr.doLetStmtParser'.
doLetStmtParser :: P (ExprLStmt GhcPs)
doLetStmtParser = withSpanAnn atSpan $ LetStmt noAnn <$> (parseLetDeclsStmtParser >>= localBindsP)

-- | 'GHC.Parser.Aihc.Internal.Expr.doBindOrExprStmtParser'.
doBindOrExprStmtParser :: P (ExprLStmt GhcPs)
doBindOrExprStmtParser =
  withSpanAnn atSpan $
    exprOrPatternBindParser exprParser exprParser (BindStmt noAnn) bodyStmt

-- | 'GHC.Parser.Aihc.Internal.Expr.exprOrPatternBindParser'.
{-# INLINE exprOrPatternBindParser #-}
exprOrPatternBindParser :: P LExpr -> P LExpr -> (LPat GhcPs -> LExpr -> a) -> (LExpr -> a) -> P a
exprOrPatternBindParser exprP rhsP bindCtor exprCtor = do
  lhs <- tryUnless startsBlockExpr exprOrPattern <|> patternBind
  case lhs of
    Left pat -> bindCtor pat <$> region "while parsing '<-' binding" rhsP
    Right expr -> pure (exprCtor expr)
  where
    exprOrPattern = do
      expr <- exprP
      mKind <- peekTokenKind
      case mKind of
        Just TkReservedAt -> failHere
        Just TkPrefixBang -> failHere
        Just TkPrefixTilde -> failHere
        Just TkReservedDoubleColon -> failHere
        _ -> pure ()
      hasArrow <- optionalTok TkReservedLeftArrow
      if hasArrow
        then Left <$> checkPattern expr
        else pure (Right expr)

    patternBind = do
      pat <- patternParser
      expectedTok TkReservedLeftArrow
      pure (Left pat)

-- | Does an expression such as @let@ or @if@ come next? No pattern starts with
-- the token of such an expression. The parser uses this only after a failure,
-- thus it is not INLINE.
startsBlockExpr :: P Bool
startsBlockExpr = maybe False (isJust . lexpBlockParserForToken NormalExprAtom) <$> peekTokenKind
{-# NOINLINE startsBlockExpr #-}

-- | 'GHC.Parser.Aihc.Internal.Expr.negateExprParser'.
negateExprParser :: P LExpr
negateExprParser = withSpanAnn atSpan $ do
  _ <- minusTokenValueParser
  operand <- negateOperandParser
  pure (NegApp noAnn operand noSyntaxExpr)

-- | 'GHC.Parser.Aihc.Internal.Expr.negateOperandParser'.
negateOperandParser :: P LExpr
negateOperandParser = lexpBlockParser <|> appExprParser

minusTokenValueParser :: P Token
minusTokenValueParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkVarSym "-" -> Just tok
      TkMinusOperator -> Just tok
      TkPrefixMinus -> Just tok
      _ -> Nothing

-- | 'GHC.Parser.Aihc.Internal.Expr.appExprParser'.
appExprParser :: P LExpr
appExprParser = appExprParserWith NormalExprAtom

-- | 'GHC.Parser.Aihc.Internal.Expr.appExprParserWith' with
-- 'GHC.Parser.Aihc.Internal.Expr.atomOrRecordExprParserWith'.
appExprParserWith :: AtomContext -> P LExpr
appExprParserWith atomContext = peekTokenOf "expression" >>= appExprParserWithToken atomContext

-- | 'appExprParserWith' after a 'peekToken' that gave the token.
appExprParserWithToken :: AtomContext -> Token -> P LExpr
appExprParserWithToken atomContext tok0 = do
  first <- headParser
  rest <- many appArg
  pure (foldl applyArg first rest)
  where
    -- The lexer gives 'TkKeywordStatic' only when StaticPointers is on.
    headParser =
      case lexTokenKind tok0 of
        TkKeywordStatic -> staticExprParser
        _ -> atomOrRecordExprParserWithToken atomContext tok0
    -- GHC does not check BlockArguments for the operand of @static@.
    staticExprParser = withSpanAnn atSpan $ do
      expectedTok TkKeywordStatic
      tok <- peekTokenOf "expression"
      HsStatic noAnn <$> fromMaybe appExprArgParser (lexpBlockParserForToken NormalExprAtom (lexTokenKind tok))
    -- A type application, or else an argument. If the type application
    -- fails, the argument parser fails at the same token, thus this parser
    -- fails at the start.
    appArg = do
      tok <- peekTokenOf "expression"
      case lexTokenKind tok of
        TkTypeApp -> Left <$> try (expectedTok TkTypeApp *> typeAtomParser)
        -- GHC rejects bare explicit namespace syntax as a function argument.
        TkKeywordType -> failExpecting "expression"
        _ -> Right <$> atomOrRecordExprParserWithToken atomContext tok
    -- GHC rejects bare explicit namespace syntax as a function argument.
    appExprArgParser = do
      tok <- peekTokenOf "expression"
      case lexTokenKind tok of
        TkKeywordType -> failExpecting "expression"
        _ -> atomOrRecordExprParserWithToken atomContext tok
    applyArg fn (Left ty) = joinSpans fn ty (HsAppType noAnn fn (HsWC noExtField ty))
    applyArg fn (Right arg) = joinSpans fn arg (HsApp noExtField fn arg)

-- | 'GHC.Parser.Aihc.Internal.Expr.atomOrRecordExprParser'.
atomOrRecordExprParser :: P LExpr
atomOrRecordExprParser = atomOrRecordExprParserWith NormalExprAtom

-- | 'GHC.Parser.Aihc.Internal.Expr.atomOrRecordExprParserWith'.
atomOrRecordExprParserWith :: AtomContext -> P LExpr
atomOrRecordExprParserWith atomContext = peekTokenOf "expression" >>= atomOrRecordExprParserWithToken atomContext

-- | 'atomOrRecordExprParserWith' after a 'peekToken' that gave the token.
atomOrRecordExprParserWithToken :: AtomContext -> Token -> P LExpr
atomOrRecordExprParserWithToken atomContext tok =
  if startsAtomOnlyForm atomContext (lexTokenKind tok)
    then atomExprParserWith atomContext
    else simpleAtomExprParserWithToken atomContext tok >>= applyRecordSuffixes

-- | Record braces and record dots after an atom. A constructor takes a
-- record construction; aihc-parser reads braces after @[]@, @()@ or @(,)@
-- as an update without @..@, which its conversion makes a construction.
applyRecordSuffixes :: LExpr -> P LExpr
applyRecordSuffixes e = do
  next <- peekTokenKind
  case next of
    Just TkSpecialLBrace -> do
      (bracesSpan, (fields, hasWildcard)) <- withSpanAnn (,) recordBracesParser
      result <-
        case e of
          L _ (HsVar _ con@(L _ conName))
            | isRdrDataCon conName ->
                let wildcard = hasWildcard && not (isExact conName && conName /= getRdrName consDataCon)
                 in pure (RecordCon noExtField con (recordBinds fields wildcard))
          _ -> RecordUpd noAnn e <$> recordUpdFieldsP fields
      applyRecordSuffixes (atSpan (combineSrcSpans (getHasLoc e) bracesSpan) result)
    Just TkRecordDot
      | recordDotMayFollow e -> do
          recordDotEnabled <- isExtensionEnabled OverloadedRecordDot
          if recordDotEnabled
            then do
              expectedTok TkRecordDot
              fieldName <- recordFieldNameParser
              let field = atSpan (nameSourceSpan fieldName) (dotField fieldName)
              applyRecordSuffixes (joinSpans e field (HsGetField noExtField e field))
            else pure e
    _ -> pure e
  where
    recordDotMayFollow expr =
      case expr of
        L _ HsEmbTy {} -> False
        _ -> True

-- | A field of a record construction or update: its name, its value, or
-- 'Nothing' for a pun, and its span.
type RecordFieldP = (Name, Maybe LExpr, SrcSpan)

-- | The fields of a record construction. For a punned field GHC's parser
-- gives a placeholder that the renamer fills in (see
-- 'GHC.Parser.PostProcess.placeHolderPunRhs').
recordBinds :: [RecordFieldP] -> Bool -> HsRecordBinds GhcPs
recordBinds fields wildcard =
  HsRecFields noAnn (map recordField fields) (recordDotDot fields wildcard)

recordField :: RecordFieldP -> LHsRecField GhcPs LExpr
recordField (name, mExpr, sp) =
  case mExpr of
    Just value -> atSpan sp (HsFieldBind (Just noAnn) (lA (fieldOcc name)) value False)
    Nothing -> atSpan sp (HsFieldBind (Just noAnn) (lA (fieldOcc name)) (lA (HsVar noExtField (lA punRdrName))) True)

-- | The fields of a record update. With OverloadedRecordUpdate, GHC's parser
-- makes each field a projection update (see
-- 'GHC.Parser.PostProcess.mkRdrRecordUpd').
recordUpdFieldsP :: [RecordFieldP] -> P (LHsRecUpdFields GhcPs)
recordUpdFieldsP fields = do
  overloaded <- ghcExtensionOn LangExt.OverloadedRecordUpdate
  if overloaded
    then OverloadedRecUpdFields noExtField <$> traverse projUpdate fields
    else pure (RegularRecUpdFields noExtField (map recordField fields))
  where
    projUpdate (name, mExpr, sp)
      | Just _ <- nameQualifier name = unsupported "qualified field in an overloaded record update"
      | otherwise =
          let nameSpan = nameSourceSpan name
              field = atSpan nameSpan (DotFieldOcc noAnn (atSpan nameSpan (FieldLabelString (textHText (nameText name)))))
              -- GHC replaces the right-hand side of a pun with the field
              -- name as a variable.
              (rhs, pun) =
                case mExpr of
                  Just value -> (value, False)
                  Nothing -> (lA (HsVar noExtField (lA (mkRdrUnqual (mkVarOccFS (textFS (nameText name)))))), True)
           in pure (atSpan sp (HsFieldBind (Just noAnn) (atSpan nameSpan (FieldLabelStrings (field :| []))) rhs pun))

dotField :: Name -> DotFieldOcc GhcPs
dotField name = DotFieldOcc noAnn (lA (FieldLabelString (textHText (nameText name))))

-- | 'GHC.Parser.Aihc.Internal.Expr.recordBracesParser'.
recordBracesParser :: P ([RecordFieldP], Bool)
recordBracesParser = do
  expectedTok TkSpecialLBrace
  braced $ do
    out <- recordFieldsWithWildcardsParser (sepEndBy recordFieldBindingParser (expectedTok TkSpecialComma))
    expectedTok TkSpecialRBrace
    pure out

-- | 'GHC.Parser.Aihc.Internal.Expr.recordFieldBindingParser'.
recordFieldBindingParser :: P RecordFieldP
recordFieldBindingParser = withSpan $ do
  fieldName <- recordFieldNameParser
  mAssign <- optionalTokThen TkReservedEquals exprParser
  pure (fieldName,mAssign,)

startsAtomOnlyForm :: AtomContext -> LexTokenKind -> Bool
startsAtomOnlyForm atomContext kind =
  case kind of
    TkKeywordProc -> atomContext == NormalExprAtom
    TkKeywordType -> True
    TkKeywordIf -> True
    TkKeywordDo -> True
    TkKeywordMdo -> True
    TkQualifiedDo {} -> True
    TkQualifiedMdo {} -> True
    TkKeywordCase -> True
    TkKeywordLet -> True
    TkReservedBackslash -> True
    _ -> False

-- | 'GHC.Parser.Aihc.Internal.Expr.atomExprParser'.
atomExprParser :: P LExpr
atomExprParser = atomExprParserWith NormalExprAtom

-- | 'GHC.Parser.Aihc.Internal.Expr.atomExprParserWith'.
atomExprParserWith :: AtomContext -> P LExpr
atomExprParserWith atomContext = do
  tok <- peekTokenOf "expression"
  case lexTokenKind tok of
    TkKeywordType -> do
      explicitNamespacesEnabled <- isExtensionEnabled ExplicitNamespaces
      requiredTypeArgumentsEnabled <- isExtensionEnabled RequiredTypeArguments
      if explicitNamespacesEnabled || requiredTypeArgumentsEnabled
        then explicitTypeExprParser
        else simpleAtomExprParserWith atomContext
    TkKeywordIf -> blockAtom ifExprParser
    TkKeywordDo -> blockAtom doExprParser
    TkKeywordMdo -> blockAtom mdoExprParser
    TkQualifiedDo {} -> blockAtom qualifiedDoExprParser
    TkQualifiedMdo {} -> blockAtom qualifiedMdoExprParser
    TkKeywordCase -> blockAtom caseExprParser
    TkKeywordLet -> blockAtom letExprParser
    TkKeywordProc
      | atomContext == NormalExprAtom -> blockAtom procExprParser
    TkReservedBackslash -> lambdaExprParser
    _ -> simpleAtomExprParserWith atomContext
  where
    blockAtom parser = do
      blockArgsEnabled <- isExtensionEnabled BlockArguments
      if blockArgsEnabled
        then parser
        else simpleAtomExprParserWith atomContext

-- | 'GHC.Parser.Aihc.Internal.Expr.simpleAtomExprParserWith'.
simpleAtomExprParserWith :: AtomContext -> P LExpr
simpleAtomExprParserWith atomContext = peekTokenOf "expression" >>= simpleAtomExprParserWithToken atomContext

-- | 'simpleAtomExprParserWith' after a 'peekToken' that gave the token.
simpleAtomExprParserWithToken :: AtomContext -> Token -> P LExpr
simpleAtomExprParserWithToken atomContext tok =
  case lexTokenKind tok of
    TkSpecialLParen -> do
      -- The token after the parenthesis is in a delimiter context.
      mAfterParen <- peekRawTokenKindAt 1
      case mAfterParen of
        Just afterParen
          | startsParenOperator afterParen ->
              try parenOperatorExprParser <|> parenExprParser
        _ -> parenExprParser
    TkPrefixMinus -> withSpanAnn atSpan $ do
      expectedTok TkPrefixMinus
      operand <- atomExprParserWith atomContext
      pure (NegApp noAnn operand noSyntaxExpr)
    TkSpecialLBracket -> listExprParser
    TkInteger i nt -> literal (integerExpr i nt (lexTokenText tok))
    TkFloat x ft -> literal (floatExpr x ft (lexTokenText tok))
    TkChar x -> literal (HsLit noExtField (HsChar NoSourceText x))
    TkCharHash x _ -> literal (HsLit noExtField (HsCharPrim NoSourceText x))
    TkString x -> literal (HsLit noExtField (stringLit x))
    TkStringHash x _ -> literal (HsLit noExtField (stringPrimLit x))
    TkKeywordUnderscore -> literal (varExpr (mkNameAt tok Nothing NameVarId "_"))
    TkQuasiQuote quoter body -> literal (HsUntypedSplice noExtField (quasiQuoteSplice quoter body))
    -- The megaparsec parser takes an implicit parameter before it calls
    -- 'GHC.Parser.Aihc.Internal.Expr.simpleAtomExprParserWith', in
    -- 'GHC.Parser.Aihc.Internal.Expr.recordBaseAtomExprParserWith' and
    -- 'GHC.Parser.Aihc.Internal.Expr.atomExprParserWith'. Each call of this
    -- parser is in one of the two, or has a keyword as the next token.
    TkImplicitParam name -> literal (HsIPVar noExtField (ipName name))
    TkSpecialUnboxedLParen -> unboxedParenExprParser
    TkOverloadedLabel lbl _ -> literal (HsOverLabel NoSourceText (textHText lbl))
    TkTHExpQuoteOpen -> thAtom (thQuoteParser TkTHExpQuoteOpen TkTHExpQuoteClose exprParser (pure . HsUntypedBracket noExtField . ExpBr noAnn))
    TkTHTypedQuoteOpen -> thAtom (thQuoteParser TkTHTypedQuoteOpen TkTHTypedQuoteClose exprParser (pure . HsTypedBracket noAnn))
    TkTHDeclQuoteOpen -> thAtom (thQuoteParser TkTHDeclQuoteOpen TkTHExpQuoteClose (bracedSemiSep BlockStrict declParser) declQuote)
    TkTHTypeQuoteOpen -> thAtom (thQuoteParser TkTHTypeQuoteOpen TkTHExpQuoteClose typeParser (pure . HsUntypedBracket noExtField . TypBr noAnn))
    TkTHPatQuoteOpen -> thAtom (thQuoteParser TkTHPatQuoteOpen TkTHExpQuoteClose nPlusKOrPatParser (pure . HsUntypedBracket noExtField . PatBr noAnn))
    TkTHQuoteTick -> thAtom thValueNameQuoteParser
    TkTHTypeQuoteTick -> thAtom thTypeNameQuoteParser
    TkTHTypedSplice -> thAtom (thSpliceParser TkTHTypedSplice (HsTypedSplice noExtField . HsTypedSpliceExpr noAnn))
    TkTHSplice -> thAtom (thSpliceParser TkTHSplice (HsUntypedSplice noExtField . HsUntypedSpliceExpr noAnn))
    _ -> varExprParserWithToken tok
  where
    literal value = let !r = atSpan (tokenSpan tok) value in r <$ takePeeked tok
    thAtom parser = do
      thAny <- thAnyEnabled
      if thAny then parser else varExprParserWithToken tok
    declQuote decls =
      case ghcDecls decls of
        Right ds -> pure (HsUntypedBracket noExtField (DecBrL noAnn (groupBinds ds)))
        Left what -> unsupported what

-- | 'GHC.Parser.Aihc.Internal.Expr.explicitTypeExprParser'.
explicitTypeExprParser :: P LExpr
explicitTypeExprParser = withSpanAnn atSpan $ do
  expectedTok TkKeywordType
  HsEmbTy noAnn . HsWC noExtField <$> typeParser

-- | 'GHC.Parser.Aihc.Internal.Common.thQuoteParser' for an expression. The
-- layout algorithm inserts no virtual token between the brackets, except
-- in the block of a declaration quote.
thQuoteParser :: LexTokenKind -> LexTokenKind -> P a -> (a -> P (HsExpr GhcPs)) -> P LExpr
thQuoteParser openTok closeTok bodyParser ctor =
  withSpanAnn atSpan $ do
    expectedTok openTok
    body <- delimited (bodyParser <* expectedTok closeTok)
    ctor body

-- | 'GHC.Parser.Aihc.Internal.Expr.thUntypedSpliceParser' and
-- 'GHC.Parser.Aihc.Internal.Expr.thTypedSpliceParser'.
thSpliceParser :: LexTokenKind -> (LExpr -> HsExpr GhcPs) -> P LExpr
thSpliceParser spliceTok ctor = withSpanAnn atSpan $ do
  expectedTok spliceTok
  ctor <$> compactSpliceBodyParser

-- | 'GHC.Parser.Aihc.Internal.Expr.compactSpliceBodyParser'.
compactSpliceBodyParser :: P LExpr
compactSpliceBodyParser = do
  tok <- peekTokenOf "expression"
  case lexTokenKind tok of
    TkReservedBackslash -> failExpecting "expression"
    TkKeywordLet -> failExpecting "expression"
    TkKeywordDo -> failExpecting "expression"
    TkKeywordMdo -> failExpecting "expression"
    TkQualifiedDo {} -> failExpecting "expression"
    TkQualifiedMdo {} -> failExpecting "expression"
    TkKeywordCase -> failExpecting "expression"
    TkKeywordIf -> failExpecting "expression"
    TkKeywordProc -> failExpecting "expression"
    TkKeywordType -> failExpecting "expression"
    _ -> atomExprParser

-- | 'GHC.Parser.Aihc.Internal.Expr.thValueNameQuoteParser': a variable, a
-- constructor, @[]@, @()@ or a tuple constructor such as @(,)@.
thValueNameQuoteParser :: P LExpr
thValueNameQuoteParser = withSpanAnn atSpan $ do
  expectedTok TkTHQuoteTick
  body <- atomExprParser
  case body of
    L _ (HsVar _ name) -> pure (HsUntypedBracket noExtField (VarBr noAnn True name))
    L _ (HsHole (HoleVar name)) -> pure (HsUntypedBracket noExtField (VarBr noAnn True name))
    _ -> failHere

-- | 'GHC.Parser.Aihc.Internal.Expr.thTypeNameQuoteParser'. GHC's parser reads
-- the name as a type variable or a type constructor (@TH_TY_QUOTE tyvar@ and
-- @TH_TY_QUOTE gtycon@ in "GHC.Parser").
thTypeNameQuoteParser :: P LExpr
thTypeNameQuoteParser = withSpanAnn atSpan $ do
  expectedTok TkTHTypeQuoteTick
  body <- typeAtomParser
  name <-
    case unLoc body of
      HsTyVar _ NotPromoted name -> pure name
      HsExplicitListTy _ NotPromoted [] -> pure (lA listTyRdrName)
      HsExplicitTupleTy _ NotPromoted [] -> pure (lA (getRdrName (tupleTyCon Boxed 0)))
      HsTupleTy _ HsBoxedOrConstraintTuple [] -> pure (lA (getRdrName (tupleTyCon Boxed 0)))
      HsTupleTy _ HsUnboxedTuple [] -> pure (lA (getRdrName (tupleTyCon Unboxed 0)))
      HsTyVar _ IsPromoted _ -> unsupported "name quote"
      HsExplicitListTy _ IsPromoted [] -> unsupported "name quote"
      HsExplicitTupleTy _ IsPromoted [] -> unsupported "name quote"
      _ -> failHere
  pure (HsUntypedBracket noExtField (VarBr noAnn False name))

-- | A variable or constructor, after a 'peekToken' that gave the token.
varExprParserWithToken :: Token -> P LExpr
varExprParserWithToken tok =
  withIdentifierName tok (failExpecting "expression") $ \name ->
    let !r = atSpan (nameSourceSpan name) (varExpr name) in r <$ takePeeked tok

startsParenOperator :: LexTokenKind -> Bool
startsParenOperator kind =
  case kind of
    TkVarSym {} -> True
    TkConSym {} -> True
    TkQVarSym {} -> True
    TkQConSym {} -> True
    TkMinusOperator -> True
    TkReservedColon -> True
    TkReservedAt -> True
    _ -> False

-- | 'GHC.Parser.Aihc.Internal.Expr.parenOperatorExprParser'.
parenOperatorExprParser :: P LExpr
parenOperatorExprParser =
  withSpanAnn atSpan $
    varExpr <$> (expectedTok TkSpecialLParen *> delimited (operatorExprNameParser <* expectedTok TkSpecialRParen))

operatorExprNameParser :: P Name
operatorExprNameParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkVarSym sym -> Just $! mkNameAt tok Nothing NameVarSym sym
      TkConSym sym -> Just $! mkNameAt tok Nothing NameConSym sym
      TkQVarSym modName sym -> Just $! mkNameAt tok (Just modName) NameVarSym sym
      TkQConSym modName sym -> Just $! mkNameAt tok (Just modName) NameConSym sym
      TkMinusOperator -> Just $! mkNameAt tok Nothing NameVarSym "-"
      TkReservedColon -> Just $! mkNameAt tok Nothing NameConSym ":"
      TkReservedAt -> Just $! mkNameAt tok Nothing NameVarSym "@"
      _ -> Nothing

-- | A tuple: GHC's parser makes @()@ and a tuple constructor such as @(,)@
-- the exact names of the constructors.
tupleExpr :: Boxity -> [Maybe LExpr] -> HsExpr GhcPs
tupleExpr boxity elems =
  case elems of
    [] -> HsVar noExtField (lA (getRdrName (tupleDataCon boxity 0)))
    _
      | all isMissing elems -> HsVar noExtField (lA (getRdrName (tupleDataCon boxity (length elems))))
      | otherwise -> ExplicitTuple noAnn (map tupArg elems) boxity
  where
    isMissing Nothing = True
    isMissing Just {} = False
    tupArg = maybe (Missing noAnn) (Present noExtField)

-- | A section, in parentheses.
sectionL :: LExpr -> Name -> HsExpr GhcPs
sectionL lhs op =
  let opExpr = operatorExpr op
   in HsPar parAnn (joinSpans lhs opExpr (SectionL noExtField lhs opExpr))

-- | 'GHC.Parser.Aihc.Internal.Expr.parenExprParser', for boxed parentheses.
-- 'unboxedParenExprParser' is for unboxed parentheses.
parenExprParser :: P LExpr
parenExprParser = withSpanAnn atSpan $ do
  expectedTok TkSpecialLParen
  delimited parenContent
  where
    parenContent = do
      closedImmediately <- optionalTok TkSpecialRParen
      if closedImmediately
        then pure (tupleExpr Boxed [])
        else try parseNegateParen <|> parseBoxedContent

    parseNegateParen = do
      minusTok <- minusTokenValueParser
      guardP (parenNegateAllowed minusTok)
      negOperand <- negateOperandParser
      let negBase = atSpan (combineSrcSpans (tokenSpan minusTok) (getHasLoc negOperand)) (NegApp noAnn negOperand noSyntaxExpr)
      rest <- many (try ((,) <$> infixOperatorParser <*> lexpParser))
      finalExpr <- withTypeSig (foldInfixL buildInfix negBase rest) >>= maybeViewPattern
      expectedTok TkSpecialRParen
      pure $
        case lexTokenKind minusTok of
          TkPrefixMinus -> unLoc finalExpr
          _ -> HsPar parAnn finalExpr

    parenNegateAllowed minusTok =
      case lexTokenKind minusTok of
        TkPrefixMinus -> True
        TkVarSym "-" -> True
        _ -> False

    parseBoxedContent =
      try parseProjectionSection
        <|> try parseSectionR
        <|> do
          mBase <- optional (try negateExprParser <|> lexpParser)
          case mBase of
            Nothing -> finishBoxed Nothing
            Just base -> infixOrSectionL base []

    -- The operands and operators after the first operand. Only the
    -- parenthesis can come after the operator of a section. Thus the parser
    -- does not go back to the operator if the next operand is not correct,
    -- and the error is in the operand.
    infixOrSectionL base operands = do
      let fullInfix = foldInfixL buildInfix base (reverse operands)
      mOp <- optional infixOperatorParser
      case mOp of
        Just op -> do
          closedAfterOperator <- optionalTok TkSpecialRParen
          if closedAfterOperator
            then pure (sectionL fullInfix op)
            else do
              operand <- region "after infix operator" lexpParser
              infixOrSectionL base ((op, operand) : operands)
        Nothing -> do
          mArrowSection <-
            if null operands
              then optional (try (arrowSectionOperatorParser <* expectedTok TkSpecialRParen))
              else pure Nothing
          case mArrowSection of
            Just op -> pure (sectionL base op)
            Nothing -> do
              finalExpr <- withTypeSig fullInfix >>= maybeViewPattern
              finishBoxed (Just finalExpr)

    -- GHC's parser gives a projection without the parentheses.
    parseProjectionSection = do
      recordDotEnabled <- isExtensionEnabled OverloadedRecordDot
      guardP recordDotEnabled
      fields <- some1 (expectedTok TkRecordDot *> recordFieldNameParser)
      expectedTok TkSpecialRParen
      pure (HsProjection noAnn (fmap dotField fields))

    parseSectionR = do
      op <- reservedAtSectionOperatorParser <|> infixOperatorParser <|> arrowSectionOperatorParser
      rhs <- exprParser
      expectedTok TkSpecialRParen
      let opExpr = operatorExpr op
      pure (HsPar parAnn (joinSpans opExpr rhs (SectionR noExtField opExpr rhs)))

    withTypeSig e = maybe e (typeSigExpr e) <$> optionalTokThen TkReservedDoubleColon typeSignatureParser

    reservedAtSectionOperatorParser =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkReservedAt -> Just $! mkNameAt tok Nothing NameVarSym "@"
          _ -> Nothing

    arrowSectionOperatorParser =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkArrowTail -> Just $! mkNameAt tok Nothing NameVarSym "-<"
          TkDoubleArrowTail -> Just $! mkNameAt tok Nothing NameVarSym "-<<"
          _ -> Nothing

    finishBoxed mFirst = do
      hasComma <- optionalTok TkSpecialComma
      case (mFirst, hasComma) of
        (Just e, False) -> do
          label "',' or ')'" (expectedTok TkSpecialRParen)
          pure (HsPar parAnn e)
        (_, True) -> do
          rest <- parseTupleElems
          pure (tupleExpr Boxed (mFirst : rest))
        (Nothing, False) -> failHere

    parseTupleElems = do
      e <- optional texprParser
      hasComma <- optionalTok TkSpecialComma
      if hasComma
        then (e :) <$> parseTupleElems
        else do
          label "',' or ')'" (expectedTok TkSpecialRParen)
          pure [e]

-- | 'GHC.Parser.Aihc.Internal.Expr.parenExprParser' for @(#@: an unboxed tuple
-- or an unboxed sum.
unboxedParenExprParser :: P LExpr
unboxedParenExprParser = withSpanAnn atSpan $ do
  expectedTok TkSpecialUnboxedLParen
  delimited $ do
    closedImmediately <- optionalTok TkSpecialUnboxedRParen
    if closedImmediately
      then pure (tupleExpr Unboxed [])
      else try leadingBarsSum <|> tupleOrSum
  where
    leadingBarsSum = do
      expectedTok TkReservedPipe
      leadingBars <- many (expectedTok TkReservedPipe)
      let altIdx = 1 + length leadingBars
      inner <- texprParser
      trailingBars <- many (expectedTok TkReservedPipe)
      expectedTok TkSpecialUnboxedRParen
      pure (ExplicitSum noAnn (altIdx + 1) (altIdx + 1 + length trailingBars) inner)

    tupleOrSum = do
      first <- optional texprParser
      hasComma <- optionalTok TkSpecialComma
      case (first, hasComma) of
        (Just e, False) -> do
          hasPipe <- optionalTok TkReservedPipe
          if hasPipe
            then do
              trailingBars <- many (expectedTok TkReservedPipe)
              expectedTok TkSpecialUnboxedRParen
              pure (ExplicitSum noAnn 1 (2 + length trailingBars) e)
            else do
              expectedTok TkSpecialUnboxedRParen
              pure (tupleExpr Unboxed [Just e])
        (_, True) -> do
          rest <- tupleElems
          pure (tupleExpr Unboxed (first : rest))
        (Nothing, False) -> failHere

    tupleElems = do
      e <- optional texprParser
      hasComma <- optionalTok TkSpecialComma
      if hasComma
        then (e :) <$> tupleElems
        else do
          expectedTok TkSpecialUnboxedRParen
          pure [e]

-- | 'GHC.Parser.Aihc.Internal.Expr.listExprParser'. GHC's parser makes @[]@
-- the constructor.
listExprParser :: P LExpr
listExprParser = withSpanAnn atSpan $ do
  expectedTok TkSpecialLBracket
  delimited $ do
    closedImmediately <- optionalTok TkSpecialRBracket
    if closedImmediately
      then pure (HsVar noExtField (lA (getRdrName nilDataCon)))
      else do
        first <- exprParser
        parseListTail first

parseListTail :: LExpr -> P (HsExpr GhcPs)
parseListTail first = listCompTailParser <|> arithFromToTailParser <|> commaTailParser <|> singletonTailParser
  where
    listCompTailParser = do
      expectedTok TkReservedPipe
      firstGroup <- compStmtParser `sepBy1` expectedTok TkSpecialComma
      moreGroups <- many (expectedTok TkReservedPipe *> (compStmtParser `sepBy1` expectedTok TkSpecialComma))
      expectedTok TkSpecialRBracket
      -- A list comprehension is a monad comprehension with
      -- MonadComprehensions (see 'GHC.Parser.PostProcess.checkMonadComp').
      monadComp <- ghcExtensionOn LangExt.MonadComprehensions
      let flavor = if monadComp then MonadComp else ListComp
          lastStmt = lA (LastStmt noExtField first Nothing noSyntaxExpr)
          parBlock stmts = ParStmtBlock noExtField (compQualStmts stmts) [] noSyntaxExpr
      pure $
        HsDo noAnn flavor . lA $
          case moreGroups of
            [] -> compQualStmts firstGroup <> [lastStmt]
            group : groups ->
              [ lA (ParStmt noExtField (parBlock firstGroup :| map parBlock (group : groups)) parsedNoExpr noSyntaxExpr),
                lastStmt
              ]

    arithFromToTailParser = do
      expectedTok TkReservedDotDot
      mTo <- optional exprParser
      expectedTok TkSpecialRBracket
      pure $
        ArithSeq noAnn Nothing $
          case mTo of
            Nothing -> From first
            Just toExpr -> FromTo first toExpr

    commaTailParser = do
      expectedTok TkSpecialComma
      second <- exprParser
      arithFromThenTailParser second <|> listTailParser second

    arithFromThenTailParser second = do
      expectedTok TkReservedDotDot
      mTo <- optional exprParser
      expectedTok TkSpecialRBracket
      pure $
        ArithSeq noAnn Nothing $
          case mTo of
            Nothing -> FromThen first second
            Just toExpr -> FromThenTo first second toExpr

    listTailParser second = do
      rest <- many (expectedTok TkSpecialComma *> exprParser)
      label "',' or ']'" (expectedTok TkSpecialRBracket)
      pure (ExplicitList noAnn (first : second : rest))

    singletonTailParser = do
      expectedTok TkSpecialRBracket
      pure (ExplicitList noAnn [first])

-- | A qualifier of a comprehension. A transform statement such as @then f@
-- takes the statements before it.
data CompItem
  = CompPlain !(ExprLStmt GhcPs)
  | CompTrans !SrcSpan !([ExprLStmt GhcPs] -> ExprStmt GhcPs)

-- | The statements of a comprehension, before the last statement.
compQualStmts :: [CompItem] -> [ExprLStmt GhcPs]
compQualStmts = reverse . foldl step []
  where
    step previous item =
      case item of
        CompPlain stmt -> stmt : previous
        CompTrans sp transform -> [atSpan sp (transform (reverse previous))]

transStmt :: TransForm -> LExpr -> Maybe LExpr -> [ExprLStmt GhcPs] -> ExprStmt GhcPs
transStmt form usingExpr byExpr previous =
  TransStmt noAnn form previous [] usingExpr byExpr noSyntaxExpr noSyntaxExpr parsedNoExpr

-- | 'GHC.Parser.Aihc.Internal.Expr.compStmtParser'.
compStmtParser :: P CompItem
compStmtParser = do
  kind <- peekTokenKind
  case kind of
    Just TkKeywordLet -> try compLetStmtParser <|> compGenOrGuardParser
    Just TkKeywordThen -> do
      transform <- isExtensionEnabled TransformListComp
      if transform
        then compTransformStmtParser
        else compGenOrGuardParser
    _ -> compGenOrGuardParser

-- | 'GHC.Parser.Aihc.Internal.Expr.compTransformStmtParser': @then f@,
-- @then f by e@, @then group by e using f@ or @then group using f@.
compTransformStmtParser :: P CompItem
compTransformStmtParser = withSpanAnn CompTrans $ do
  expectedTok TkKeywordThen
  next <- peekTokenKind
  case next of
    Just (TkVarId "group") -> do
      varIdTok "group"
      afterGroup <- peekTokenKind
      case afterGroup of
        Just TkKeywordBy -> do
          expectedTok TkKeywordBy
          e <- compTransformExprParser
          expectedTok TkKeywordUsing
          f <- exprParser
          pure (transStmt GroupForm f (Just e))
        Just TkKeywordUsing -> do
          expectedTok TkKeywordUsing
          f <- exprParser
          pure (transStmt GroupForm f Nothing)
        _ -> failHere
    _ -> do
      f <- compTransformExprParser
      hasBy <- optionalTok TkKeywordBy
      if hasBy
        then do
          e <- exprParser
          pure (transStmt ThenForm f (Just e))
        else pure (transStmt ThenForm f Nothing)

-- | 'GHC.Parser.Aihc.Internal.Expr.compTransformExprParser'. The @by@ and
-- @using@ tokens are keywords, thus no atom can start with them. The only
-- difference to 'exprParser' is that this parser takes no SCC pragma.
compTransformExprParser :: P LExpr
compTransformExprParser = label "expression" $
  do
    base <- exprInfixChainParser compTransformLexpParser
    mType <- optionalTokThen TkReservedDoubleColon typeSignatureParser
    pure (maybe base (typeSigExpr base) mType)
  where
    compTransformLexpParser = do
      kind <- lexTokenKind <$> peekToken
      case lexpBlockParserForToken NormalExprAtom kind of
        Just blockParser -> blockParser
        Nothing -> try negateExprParser <|> appExprParser

compGenOrGuardParser :: P CompItem
compGenOrGuardParser =
  withSpanAnn (\sp stmt -> CompPlain (atSpan sp stmt)) $
    exprOrPatternBindParser exprParser exprParser (BindStmt noAnn) bodyStmt

compLetStmtParser :: P CompItem
compLetStmtParser =
  withSpanAnn (\sp stmt -> CompPlain (atSpan sp stmt)) $
    LetStmt noAnn <$> (parseLetDeclsStmtParser >>= localBindsP)

-------------------------------------------------------------------------------
-- Helpers

startsInfixOperator :: LexTokenKind -> Bool
startsInfixOperator kind =
  case kind of
    TkVarSym {} -> True
    TkConSym {} -> True
    TkPrefixPercent -> True
    TkQVarSym {} -> True
    TkQConSym {} -> True
    TkMinusOperator -> True
    TkReservedColon -> True
    TkSpecialBacktick -> True
    _ -> False

foldInfixL :: (a -> (op, a) -> a) -> a -> [(op, a)] -> a
foldInfixL = foldl

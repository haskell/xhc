{-# LANGUAGE GHC2021, ImplicitPrelude #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The pieces of GHC's parsed syntax tree that the patched aihc-parser
-- builds while it parses (@-fparser=aihc@).
--
-- aihc-parser built its own syntax tree, which a second pass converted to
-- GHC's. xhc's copy of the parser builds GHC's tree directly. This module
-- has what the construction sites share: names, literals, pragmas and a few
-- shapes of declarations. The rules come from the former conversion, which
-- came from aihc-parser-compat (public domain, Unlicense): the tree must be
-- the one GHC's parser builds, except for exact-print annotations and
-- comments, which it leaves out.
module GHC.Parser.Aihc.Build
  ( -- * Names
    Name (..),
    UnqualifiedName (..),
    BinderName,
    OperatorName,
    NameType (..),
    qualifyName,
    nameToUnqualified,
    nameFromText,
    isConLikeName,
    isConLikeNameType,
    isConsName,
    termNameSpace,
    typeNameSpace,
    rdrNameIn,
    toRdrName,
    lName,
    lNameIn,
    lTcName,
    lUName,
    lUNameIn,
    lTypeName,
    tyVarRdrName,
    hsModName,
    textModuleName,
    ipName,

    -- * Text
    textFS,
    textHText,

    -- * Locations
    atSpan,
    relocate,
    lA,
    parAnn,

    -- * Literals
    sourceTextOf,
    integralLit,
    fractionalLit,
    integerExpr,
    floatExpr,
    stringLit,
    stringPrimLit,
    stringLiteral,
    sccLabel,
    quasiQuoteSplice,

    -- * Pragmas
    ghcPragma,
    inlineKeywords,
    pragmaActivation,
    pragmaTarget,
    isOperatorText,

    -- * Types
    multAnn,
    ArrowKind (..),
    modifier,
    linearModifier,
    builtinTupleTyName,
    listTyRdrName,
    qualifiedSymbolTextRdrName,
    stripParTy,
    joinSpans,
    TyVarBinder (..),
    Telescope (..),
    forallTele,
    toTyVarBndr,
    toInvisibleTyVarBndr,
    toQTyVarBndr,
    hsContext,
    wildcardTy,
    toSigType,
    toSigWcType,

    -- * Records
    recordDotDot,
    fieldOcc,

    -- * Bindings
    PDecl (..),
    ghcDecls,
    groupBinds,
    matchGroup,
    plainGRHSs,
    functionBind,
    patternBind,
    localBinds,
    whereBinds,
    punRdrName,
    parsedNoExpr,
  )
where

import Data.ByteString.Char8 qualified as BS
import Data.Char (GeneralCategory (..), generalCategory, isAlphaNum, isAscii, isDigit, isHexDigit, isSpace, toLower)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isNothing, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Read qualified as TR
import GHC.Builtin.WiredIn.Types (consDataCon, listTyConName, tupleDataCon, tupleTyCon)
import GHC.Data.OrdList (toOL)
import GHC.Hs
import GHC.Parser.Aihc.Internal.Flat.Tokens (textFS, textHText)
import GHC.Parser.Aihc.Syntax (FloatType (..), NameType (..), NumericType (..))
import GHC.Parser.PostProcess (cvTopDecls)
import GHC.Types.Basic
import GHC.Types.InlinePragma (ActivationGhc, ActivationX (..), InlineSpec (..), RuleMatchInfo (..))
import GHC.Types.Name.Occurrence (NameSpace, dataName, mkOccNameFS, mkVarOcc, tcClsName, tvName, varName)
import GHC.Types.Name.Reader (RdrName, getRdrName, mkRdrQual, mkRdrUnqual, nameRdrName)
import GHC.Types.SourceText
import GHC.Types.SrcLoc
import GHC.Unit.Module.Name (ModuleName, mkModuleNameFS, toHsModuleName)
import Language.Haskell.Syntax.Module.Name (HsModuleName)
import Language.Haskell.Syntax.Specificity (Specificity (..))

------------------------------------------------------------------------
-- Names

-- | A possibly qualified name, as the token gives it. The construction
-- site picks its name space.
data Name = Name
  { nameQualifier :: !(Maybe Text),
    nameType :: !NameType,
    nameText :: !Text,
    nameSourceSpan :: !SrcSpan
  }

-- | An unqualified name.
data UnqualifiedName = UnqualifiedName
  { unqualifiedNameType :: !NameType,
    unqualifiedNameText :: !Text,
    unqualifiedNameSourceSpan :: !SrcSpan
  }

type BinderName = UnqualifiedName

type OperatorName = UnqualifiedName

qualifyName :: Maybe Text -> UnqualifiedName -> Name
qualifyName qualifier (UnqualifiedName ty txt sp) = Name qualifier ty txt sp
{-# INLINE qualifyName #-}

nameToUnqualified :: Name -> UnqualifiedName
nameToUnqualified name = UnqualifiedName (nameType name) (nameText name) (nameSourceSpan name)
{-# INLINE nameToUnqualified #-}

-- | A name from its text, without a span: a qualifier before the last dot
-- of an identifier, and the type from the first character.
nameFromText :: Text -> Name
nameFromText text =
  case T.breakOnEnd "." text of
    (qualifierDot, local)
      | not (T.null qualifierDot),
        not (T.null local),
        isModulePathText (T.dropEnd 1 qualifierDot) ->
          Name (Just (T.dropEnd 1 qualifierDot)) (textNameType local) local noSrcSpan
    _ -> Name Nothing (textNameType text) text noSrcSpan
  where
    textNameType t =
      case T.uncons t of
        Just (':', _) -> NameConSym
        Just (c, _)
          | isConIdentifierStartChar c -> NameConId
          | isIdentifierStartChar c -> NameVarId
        _ -> NameVarSym

isConLikeNameType :: NameType -> Bool
isConLikeNameType ty =
  case ty of
    NameConId -> True
    NameConSym -> True
    _ -> False
{-# INLINE isConLikeNameType #-}

isConLikeName :: Name -> Bool
isConLikeName = isConLikeNameType . nameType
{-# INLINE isConLikeName #-}

-- | Whether a name is the unqualified @:@. GHC's parser gives it the exact
-- name of the list constructor everywhere.
isConsName :: Name -> Bool
isConsName name = isNothing (nameQualifier name) && nameText name == ":"

-- GHC's parser picks the name space of a name from where it occurs, and the
-- renamer depends on it. Expressions, patterns, signatures and fixity
-- declarations use the term-level name spaces ('varName' for variables and
-- variable operators, 'dataName' for constructors). Types use 'tcClsName'
-- for constructors and all operators, and 'tvName' for type variables
-- (@qtycon@, @qtyconsym@ and @tyvarid@ in "GHC.Parser").

-- | The term-level name space of a name type.
termNameSpace :: NameType -> NameSpace
termNameSpace ty =
  case ty of
    NameVarId -> varName
    NameVarSym -> varName
    NameConId -> dataName
    NameConSym -> dataName

-- | The name space of an unpromoted name in a type: a lowercase name, such
-- as a type variable, the type variable operator in @a \`op\` b@ or a
-- qualified @M.a@, is in 'tvName' (@tyvarop@ and the @QVARID@ case of
-- @atype@), and every other name, variable operators such as @+@ and @~@
-- included, in 'tcClsName' (@qtyconop@).
typeNameSpace :: NameType -> NameSpace
typeNameSpace ty =
  case ty of
    NameVarId -> tvName
    _ -> tcClsName

-- | The reader name of a name in the given name space.
rdrNameIn :: NameSpace -> Name -> RdrName
rdrNameIn ns name
  | isConsName name = getRdrName consDataCon
  | otherwise =
      case nameQualifier name of
        Nothing -> mkRdrUnqual occ
        Just qualifier -> mkRdrQual (textModuleName qualifier) occ
  where
    occ = mkOccNameFS ns (textFS (nameText name))

-- | The reader name of a name in its term-level name space.
toRdrName :: Name -> RdrName
toRdrName name = rdrNameIn (termNameSpace (nameType name)) name

-- | A name at its own span, in its term-level name space.
lName :: (HasAnnotation e) => Name -> GenLocated e RdrName
lName name = atSpan (nameSourceSpan name) (toRdrName name)
{-# INLINE lName #-}

-- | A name at its own span, in the given name space.
lNameIn :: (HasAnnotation e) => NameSpace -> Name -> GenLocated e RdrName
lNameIn ns name = atSpan (nameSourceSpan name) (rdrNameIn ns name)
{-# INLINE lNameIn #-}

-- | The declared name of a type constructor, class or type family, or of a
-- standalone kind signature or role annotation, which GHC's parser puts in
-- 'tcClsName' (see @oqtycon@ and 'GHC.Parser.PostProcess.checkTyClHdr').
lTcName :: (HasAnnotation e) => Name -> GenLocated e RdrName
lTcName = lNameIn tcClsName
{-# INLINE lTcName #-}

-- | An unqualified name at its own span, in its term-level name space.
lUName :: (HasAnnotation e) => UnqualifiedName -> GenLocated e RdrName
lUName = lName . qualifyName Nothing
{-# INLINE lUName #-}

-- | An unqualified name at its own span, in the given name space.
lUNameIn :: (HasAnnotation e) => NameSpace -> UnqualifiedName -> GenLocated e RdrName
lUNameIn ns = lNameIn ns . qualifyName Nothing
{-# INLINE lUNameIn #-}

-- | A name in a type. Written with a quote, as in @'Just@, it is in the
-- term-level name space (@SIMPLEQUOTE qcon@ and @SIMPLEQUOTE var@ in
-- "GHC.Parser"). Otherwise it is in 'typeNameSpace', even a data constructor
-- used as a type under DataKinds: the renamer resolves that one later.
lTypeName :: (HasAnnotation e) => PromotionFlag -> Name -> GenLocated e RdrName
lTypeName promotion name =
  case promotion of
    IsPromoted -> lName name
    NotPromoted -> lNameIn (typeNameSpace (nameType name)) name

-- | A type variable that the parser gives as text, as in a binder or a
-- functional dependency.
tyVarRdrName :: Text -> RdrName
tyVarRdrName = mkRdrUnqual . mkOccNameFS tvName . textFS

hsModName :: Text -> HsModuleName
hsModName = toHsModuleName . textModuleName

textModuleName :: Text -> ModuleName
textModuleName = mkModuleNameFS . textFS

-- | An implicit parameter. The lexer keeps the question mark.
ipName :: Text -> HsIPName
ipName name = HsIPName (textHText (T.dropWhile (== '?') name))

------------------------------------------------------------------------
-- Locations

-- | A located node at a span.
atSpan :: (HasAnnotation e) => SrcSpan -> a -> GenLocated e a
atSpan sp = L (noAnnSrcSpan sp)
{-# INLINE atSpan #-}

-- | Move a located node to a span.
relocate :: (HasAnnotation e) => SrcSpan -> GenLocated e a -> GenLocated e a
relocate sp (L _ x) = atSpan sp x
{-# INLINE relocate #-}

lA :: (HasAnnotation e) => a -> GenLocated e a
lA = noLocA
{-# INLINE lA #-}

parAnn :: (EpToken "(", EpToken ")")
parAnn = (noAnn, noAnn)

------------------------------------------------------------------------
-- Literals

sourceTextOf :: Text -> SourceText
sourceTextOf = SourceText . textFS

-- | An integer literal. GHC's lexer marks it negative if its text starts
-- with a minus sign, which it does under NegativeLiterals (see @tok_num@ in
-- "GHC.Parser.Lexer").
integralLit :: Integer -> Text -> IntegralLit GhcPs
integralLit value raw = IL (sourceTextOf raw) (negativeLiteral value raw) value

negativeLiteral :: (Num a, Ord a) => a -> Text -> Bool
negativeLiteral value raw
  | T.null raw = value < 0
  | otherwise = "-" `T.isPrefixOf` raw

-- | A fractional literal, split into a significand and an exponent the way
-- GHC's lexer splits it (see @readFractionalLit@ and @readHexFractionalLit@
-- in "GHC.Parser.Lexer", and 'GHC.Utils.Misc.readSignificandExponentPair'):
-- the exponent of a decimal literal is a power of 10, and that of a
-- hexadecimal one, such as @0x1.8p3@, a power of 2.
fractionalLit :: Rational -> Text -> FractionalLit GhcPs
fractionalLit value raw =
  FL (sourceTextOf raw) (negativeLiteral value raw) (value / (base ^^ exponent')) exponent' expBase
  where
    token = filter (/= '_') (dropWhile (== '-') (T.unpack raw))
    hex =
      case token of
        '0' : x : _ -> x == 'x' || x == 'X'
        _ -> False
    (base, expBase, exponentMarks, digitsPerUnit, isMantissaDigit)
      | hex = (2, Base2, "pP", 4, isHexDigit)
      | otherwise = (10, Base10, "eE", 1, isDigit)
    mantissa = takeWhile (`notElem` (exponentMarks ++ "#")) (if hex then drop 2 token else token)
    exponentText =
      case dropWhile (`notElem` exponentMarks) token of
        [] -> ""
        _ : rest -> takeWhile (\c -> c == '+' || c == '-' || isDigit c) rest
    explicitExponent =
      case dropWhile (== '+') exponentText of
        text | [(e, "")] <- reads text -> e
        _ -> 0
    fractionalDigits =
      case dropWhile (/= '.') mantissa of
        [] -> 0
        _ : rest -> length (takeWhile isMantissaDigit rest)
    exponent' = explicitExponent - digitsPerUnit * fromIntegral fractionalDigits

-- | An integer literal, from its value, its suffix and its text.
integerExpr :: Integer -> NumericType -> Text -> HsExpr GhcPs
integerExpr value numeric raw =
  case numeric of
    TInteger -> HsOverLit noExtField (mkHsIntegral (integralLit value raw))
    TIntHash -> HsLit noExtField (HsIntPrim NoSourceText value)
    TWordHash -> HsLit noExtField (HsWordPrim NoSourceText value)
    TInt8Hash -> HsLit noExtField (HsInt8Prim NoSourceText value)
    TInt16Hash -> HsLit noExtField (HsInt16Prim NoSourceText value)
    TInt32Hash -> HsLit noExtField (HsInt32Prim NoSourceText value)
    TInt64Hash -> HsLit noExtField (HsInt64Prim NoSourceText value)
    TWord8Hash -> HsLit noExtField (HsWord8Prim NoSourceText value)
    TWord16Hash -> HsLit noExtField (HsWord16Prim NoSourceText value)
    TWord32Hash -> HsLit noExtField (HsWord32Prim NoSourceText value)
    TWord64Hash -> HsLit noExtField (HsWord64Prim NoSourceText value)

-- | A fractional literal.
floatExpr :: Rational -> FloatType -> Text -> HsExpr GhcPs
floatExpr value floatTy raw =
  let lit = fractionalLit value raw
   in case floatTy of
        TFractional -> HsOverLit noExtField (mkHsFractional lit)
        TFloatHash -> HsLit noExtField (HsFloatPrim noExtField lit)
        TDoubleHash -> HsLit noExtField (HsDoublePrim noExtField lit)

stringLit :: Text -> HsLit GhcPs
stringLit value = HsString NoSourceText (textHText value)

-- | A @"..."#@ literal. Each character is a byte.
stringPrimLit :: Text -> HsLit GhcPs
stringPrimLit value = HsStringPrim NoSourceText (BS.pack (T.unpack value))

stringLiteral :: Text -> StringLiteral GhcPs
stringLiteral label = StringLiteral {sl_src = NoSourceText, sl_fs = textHText label}

-- | The cost-centre name of an @SCC@ pragma. aihc-parser keeps the quotes of
-- @{-# SCC "name" #-}@; GHC stores the string's value.
sccLabel :: Text -> Text
sccLabel label =
  case reads (T.unpack label) of
    [(value, rest)] | all isSpace rest -> T.pack value
    _ -> label

-- | A quasi-quotation. GHC's lexer reads the quoter as a variable.
quasiQuoteSplice :: Text -> Text -> HsUntypedSplice GhcPs
quasiQuoteSplice quoter body =
  HsQuasiQuote noExtField (lNameIn varName (nameFromText quoter)) (lA (textHText body))

------------------------------------------------------------------------
-- Pragmas

-- | A pragma as GHC's lexer reads it: its keyword, in lower case and with
-- GHC's spelling variants replaced (@noinline@ by @notinline@, @specialise@
-- by @specialize@ and @constructorlike@ by @conlike@), and the text after
-- the keyword. The keyword of an @INLINE CONLIKE@ pragma and the like has
-- two words. 'Nothing' for a pragma that GHC does not know: its lexer makes
-- it a comment (see @oneWordPrags@ and @twoWordPrags@ in "GHC.Parser.Lexer").
ghcPragma :: Text -> Maybe (String, Text)
ghcPragma rawText
  | not (null word2),
    Just (c, _) <- T.uncons rest1,
    isSpace c,
    twoWords `elem` twoWordPragmas =
      Just (twoWords, rest2)
  | word1 `elem` oneWordPragmas = Just (word1, rest1)
  | otherwise = Nothing
  where
    raw = T.strip rawText
    body = maybe raw id (T.stripPrefix "{-#" raw >>= T.stripSuffix "#-}")
    (word1, rest1) = pragmaWord body
    (word2, rest2) = pragmaWord rest1
    twoWords = word1 ++ " " ++ word2
    pragmaWord text =
      let (word, rest) = T.span (\c -> isAlphaNum c || c == '_') (T.stripStart text)
       in (canonical (map toLower (T.unpack word)), rest)
    canonical word =
      case word of
        "noinline" -> "notinline"
        "specialise" -> "specialize"
        "constructorlike" -> "conlike"
        _ -> word
    oneWordPragmas =
      [ "rules", "inline", "inlinable", "inlineable", "notinline", "opaque", "specialize", "source", "warning",
        "deprecated", "scc", "unpack", "nounpack", "ann", "minimal", "overlaps", "overlappable", "overlapping",
        "incoherent", "ctype", "complete", "column"
      ]
    twoWordPragmas = ["inline conlike", "notinline conlike", "specialize inline", "specialize notinline"]

-- | The inlining pragmas, by their keywords as 'ghcPragma' gives them, with
-- the inline specification and rule-matching behaviour that GHC's lexer
-- gives each.
inlineKeywords :: [(String, (InlineSpec, RuleMatchInfo))]
inlineKeywords =
  [ ("inline", (Inline, FunLike)),
    ("inlinable", (Inlinable, FunLike)),
    ("inlineable", (Inlinable, FunLike)),
    ("notinline", (NoInline, FunLike)),
    ("inline conlike", (Inline, ConLike)),
    ("notinline conlike", (NoInline, ConLike))
  ]

-- | The optional activation at the start of the rest of an inlining pragma,
-- @[n]@ or @[~n]@ (@explicit_activation@ in "GHC.Parser"), and the text
-- after it. 'Nothing' for an activation that this parser does not read.
pragmaActivation :: Text -> Maybe (Maybe ActivationGhc, Text)
pragmaActivation text =
  case T.uncons (T.stripStart text) of
    Just ('[', inner)
      | (phaseText, rest) <- T.breakOn "]" inner,
        Just (']', after) <- T.uncons rest ->
          let phase = T.strip phaseText
              (before, digits) =
                case T.uncons phase of
                  Just ('~', more) -> (True, T.strip more)
                  _ -> (False, phase)
           in case TR.decimal digits of
                Right (n, "") -> Just (Just (if before then ActiveBefore n else ActiveAfter n), after)
                _ -> Nothing
    _ -> Just (Nothing, text)

-- | The name that an inlining pragma is about: a variable or constructor
-- (@qvarcon@ in "GHC.Parser"), or only a variable for OPAQUE (@qvar@). It is
-- a possibly qualified identifier, which may end in @#@ under MagicHash, or
-- an operator in parentheses. The first argument tells whether MagicHash is
-- on, the second whether a constructor is allowed.
pragmaTarget :: Bool -> Bool -> Text -> Maybe (LIdP GhcPs)
pragmaTarget magicHash allowCon text =
  case targetName of
    Just name
      | allowCon || not (isConLikeName name) -> Just (lA (toRdrName name))
    _ -> Nothing
  where
    target = T.strip text
    targetName =
      case T.uncons target of
        Just ('(', inner) | Just op <- T.stripSuffix ")" inner -> operatorName (T.strip op)
        _ -> identifierName target
    identifierName name =
      case T.splitOn "." name of
        [] -> Nothing
        parts ->
          let qualifier = init parts
              local = last parts
           in if all isModuleSegmentText qualifier && local /= "_"
                then (\ty -> Name (qualifierText qualifier) ty local noSrcSpan) <$> identifierType local
                else Nothing
    identifierType local =
      let base
            | magicHash = T.dropWhileEnd (== '#') local
            | otherwise = local
       in case T.uncons base of
            Just (c, rest)
              | T.all isIdentChar rest,
                isConIdentifierStartChar c ->
                  Just NameConId
              | T.all isIdentChar rest,
                isIdentifierStartChar c ->
                  Just NameVarId
            _ -> Nothing
    operatorName op =
      case qualifiedSymbolTextParts op of
        Just (qualifier, symbol) | isOperatorText symbol -> Just (symbolName (Just qualifier) symbol)
        Just _ -> Nothing
        Nothing
          | isOperatorText op -> Just (symbolName Nothing op)
          | otherwise -> Nothing
    symbolName qualifier symbol =
      Name qualifier (if ":" `T.isPrefixOf` symbol then NameConSym else NameVarSym) symbol noSrcSpan
    qualifierText [] = Nothing
    qualifierText parts = Just (T.intercalate "." parts)

-- | Whether a text is an operator that is not reserved syntax.
isOperatorText :: Text -> Bool
isOperatorText op =
  not (T.null op)
    && T.all isSymbolChar op
    && op `notElem` ["..", "::", "=", "\\", "|", "<-", "->", "@", "=>"]
    && not (T.length op >= 2 && T.all (== '-') op)
  where
    isSymbolChar c
      | c `elem` ("!#$%&*+./<=>?@\\^|-~:" :: String) = True
      | isAscii c = False
      | otherwise = generalCategory c `elem` [MathSymbol, CurrencySymbol, ModifierSymbol, OtherSymbol, DashPunctuation, OtherPunctuation]

------------------------------------------------------------------------
-- Types

-- | The kind of a function arrow.
data ArrowKind
  = ArrowUnrestricted
  | -- | @%1 ->@ or @⊸@. aihc does not tell them apart; GHC's tree gets the
    -- former.
    ArrowLinear
  | ArrowExplicit (LHsType GhcPs)

multAnn :: ArrowKind -> HsModifiedFunArr GhcPs
multAnn arrow =
  case arrow of
    ArrowUnrestricted -> HsModifiedFunArr noExtField [] standardArr
    ArrowLinear -> HsModifiedFunArr noExtField [linearModifier] standardArr
    ArrowExplicit ty -> HsModifiedFunArr noExtField [modifier ty] standardArr
  where
    standardArr = HsStandardArr (EpArrow noAnn)

modifier :: LHsType GhcPs -> LHsModifier GhcPs
modifier ty = lA (HsModifier noAnn ty)

linearModifier :: LHsModifier GhcPs
linearModifier = modifier (lA (HsTyLit noExtField (HsNatural noExtField (IL NoSourceText False 1))))

-- | The name of the tuple constructor @(,)@ in a type: the type constructor
-- with ListTuplePuns, the data constructor without (see
-- 'GHC.Parser.PostProcess.mkTupleSyntaxTycon').
builtinTupleTyName :: Bool -> Boxity -> Int -> RdrName
builtinTupleTyName listTuplePuns boxity arity
  | listTuplePuns = getRdrName (tupleTyCon boxity arity)
  | otherwise = getRdrName (tupleDataCon boxity arity)

listTyRdrName :: RdrName
listTyRdrName = nameRdrName listTyConName

-- | An operator in a type, given as text.
qualifiedSymbolTextRdrName :: Text -> RdrName
qualifiedSymbolTextRdrName text =
  case qualifiedSymbolTextParts text of
    Just (qualifier, symbol) -> rdrNameIn tcClsName (Name (Just qualifier) (symbolType symbol) symbol noSrcSpan)
    Nothing -> rdrNameIn tcClsName (Name Nothing (symbolType text) text noSrcSpan)
  where
    symbolType symbol
      | Just (':', _) <- T.uncons symbol = NameConSym
      | otherwise = NameVarSym

-- | The elements of a promoted list or tuple lose their parentheses.
stripParTy :: LHsType GhcPs -> LHsType GhcPs
stripParTy ty =
  case ty of
    L _ (HsParTy _ inner) -> stripParTy inner
    _ -> ty

-- | A node at the span from the start of one node to the end of another.
joinSpans :: (HasLoc a, HasLoc b, HasAnnotation e) => a -> b -> c -> GenLocated e c
joinSpans from to = atSpan (combineSrcSpans (getHasLoc from) (getHasLoc to))
{-# INLINE joinSpans #-}

-- | A type variable binder: @a@, @(a :: k)@, @{a}@, @{a :: k}@ or @\@a@.
data TyVarBinder = TyVarBinder
  { tyVarBinderSpan :: !SrcSpan,
    tyVarBinderName :: !Text,
    tyVarBinderKind :: !(Maybe (LHsType GhcPs)),
    -- | @{a}@: an inferred binder of a @forall@.
    tyVarBinderInferred :: !Bool,
    -- | @\@a@: an invisible binder of a declaration head.
    tyVarBinderInvisible :: !Bool
  }

-- | The binders of a @forall@, and whether it is a visible @forall a ->@.
data Telescope = Telescope !Bool ![TyVarBinder]

forallTele :: Telescope -> HsForAllTelescope GhcPs
forallTele (Telescope visible binders)
  | visible = HsForAllVis noAnn (map (toTyVarBndr ()) binders)
  | otherwise = HsForAllInvis noAnn (map toInvisibleTyVarBndr binders)

toInvisibleTyVarBndr :: TyVarBinder -> LHsTyVarBndr Specificity GhcPs
toInvisibleTyVarBndr binder =
  toTyVarBndr (if tyVarBinderInferred binder then InferredSpec else SpecifiedSpec) binder

-- | A binder of a declaration head.
toQTyVarBndr :: TyVarBinder -> LHsTyVarBndr (HsBndrVis GhcPs) GhcPs
toQTyVarBndr binder =
  toTyVarBndr (if tyVarBinderInvisible binder then HsBndrInvisible noAnn else HsBndrRequired noExtField) binder

-- | GHC's parser makes a binder @_@ a wildcard (see @tyvar_wc@ in
-- "GHC.Parser").
toTyVarBndr :: flag -> TyVarBinder -> LHsTyVarBndr flag GhcPs
toTyVarBndr flag binder =
  atSpan (tyVarBinderSpan binder) (HsTvb noAnn flag var kind)
  where
    var
      | tyVarBinderName binder == "_" = HsBndrWildCard (HoleVar (lA unnamedHoleRdrName))
      | otherwise = HsBndrVar noExtField (lA (tyVarRdrName (tyVarBinderName binder)))
    kind = maybe (HsBndrNoKind noExtField) (HsBndrKind noExtField) (tyVarBinderKind binder)

hsContext :: [LHsType GhcPs] -> LHsContext GhcPs
hsContext tys = lA (HsContext noAnn tys)

-- | @_@ in a type.
wildcardTy :: HsType GhcPs
wildcardTy = HsWildCardTy (HoleVar (lA unnamedHoleRdrName))

-- | A type signature. An invisible @forall@ at the top is the outer @forall@
-- of the signature.
toSigType :: LHsType GhcPs -> LHsSigType GhcPs
toSigType ty@(L l body) =
  case body of
    HsForAllTy _ (HsForAllInvis _ binders) inner -> L l (HsSig noExtField (HsOuterExplicit noAnn binders) inner)
    _ -> L l (HsSig noExtField (HsOuterImplicit noExtField) ty)

toSigWcType :: LHsType GhcPs -> LHsSigWcType GhcPs
toSigWcType ty = HsWC noExtField (toSigType ty)

------------------------------------------------------------------------
-- Records

-- | The @..@ of a record construction or pattern. GHC records the number of
-- fields before it (see 'GHC.Parser.PostProcess.mk_rec_fields').
recordDotDot :: [a] -> Bool -> Maybe (LocatedA RecFieldsDotDot)
recordDotDot fields wildcard
  | wildcard = Just (lA (RecFieldsDotDot (length fields)))
  | otherwise = Nothing

fieldOcc :: Name -> FieldOcc GhcPs
fieldOcc name = FieldOcc noExtField (lName name)

------------------------------------------------------------------------
-- Bindings

-- | Group the equations of each function into one binding, as GHC's parser
-- does (see 'GHC.Parser.PostProcess.getMonoBindAll'). The parser gives each
-- equation as a binding of its own.
groupBinds :: [LHsDecl GhcPs] -> [LHsDecl GhcPs]
groupBinds = cvTopDecls . toOL

matchGroup :: (HasAnnotation (Anno [LMatch GhcPs body])) => [LMatch GhcPs body] -> MatchGroup GhcPs body
matchGroup matches = MG (FromSource, noAnn) (lA matches)

-- | A declaration as the parser gives it.
data PDecl
  = -- | A declaration of GHC's tree.
    PDecl !(LHsDecl GhcPs)
  | -- | @?x = e@, which GHC allows only in a local binding group: its span,
    -- its name, its expression, and whether a @where@ clause follows.
    PDeclImplicitParam !SrcSpan !Text !(LHsExpr GhcPs) !Bool
  | -- | A pragma that GHC's lexer makes a comment.
    PDeclDropped

-- | The declarations of a top-level declaration list or of a declaration
-- quote.
ghcDecls :: [PDecl] -> Either Text [LHsDecl GhcPs]
ghcDecls = go
  where
    go [] = Right []
    go (decl : rest) =
      case decl of
        PDecl d -> (d :) <$> go rest
        PDeclDropped -> go rest
        PDeclImplicitParam {} -> Left "top-level implicit parameter binding"

-- | A right-hand side without guards.
plainGRHSs :: (Anno (GRHS GhcPs (LocatedA (body GhcPs))) ~ EpAnnCO) => LocatedA (body GhcPs) -> LHsLocalBinds GhcPs -> GRHSs GhcPs (LocatedA (body GhcPs))
plainGRHSs body binds = GRHSs emptyComments (lA (GRHS noAnn [] body) :| []) binds

-- | A binding of a function equation, or of a variable for an equation
-- without arguments.
functionBind :: SrcSpan -> LexicalFixity -> UnqualifiedName -> [LPat GhcPs] -> GRHSs GhcPs (LHsExpr GhcPs) -> HsBind GhcPs
functionBind sp fixity name pats rhs =
  case pats of
    [] -> patternBind [] (atSpan (unqualifiedNameSourceSpan name) (VarPat noExtField funName)) rhs
    _ -> FunBind noExtField funName (matchGroup [atSpan sp (Match noExtField (FunRhs funName fixity NoSrcStrict noAnn) (lA pats) rhs)])
  where
    funName = lUName name

-- | A pattern binding. Without a multiplicity, GHC's parser makes a binding
-- of a variable, or of a strict variable, a function binding.
patternBind :: [LHsModifier GhcPs] -> LPat GhcPs -> GRHSs GhcPs (LHsExpr GhcPs) -> HsBind GhcPs
patternBind mults pat rhs =
  case (mults, pat) of
    ([], L _ (VarPat _ name)) -> varBind NoSrcStrict name
    ([], L _ (BangPat _ (L _ (VarPat _ name)))) -> varBind SrcStrict name
    _ -> PatBind noExtField pat mults rhs
  where
    varBind strictness name =
      FunBind noExtField name (matchGroup [lA (Match noExtField (FunRhs name Prefix strictness noAnn) (lA []) rhs)])

-- | A @let@ or @where@ binding group. GHC represents a group of @?x = e@
-- bindings as 'HsIPBinds'; such a binding cannot be in a group with other
-- bindings. An empty group is an empty 'ValBinds', as in GHC's parser.
localBinds :: [PDecl] -> Either Text (LHsLocalBinds GhcPs)
localBinds pdecls
  | not (null decls),
    all isImplicitParam decls =
      (\binds -> lA (HsIPBinds noAnn (IPBinds noExtField binds))) <$> traverse ipBind decls
  | otherwise = do
      plain <- traverse plainDecl decls
      binds <- traverse valBind (groupBinds plain)
      Right (lA (HsValBinds noAnn (lA (ValBinds noAnn binds))))
  where
    decls = filter (not . isDropped) pdecls
    isDropped PDeclDropped = True
    isDropped _ = False
    isImplicitParam PDeclImplicitParam {} = True
    isImplicitParam _ = False
    ipBind decl =
      case decl of
        PDeclImplicitParam sp name expr hasWhere
          | hasWhere -> Left "where clause on an implicit parameter binding"
          | otherwise -> Right (atSpan sp (IPBind noAnn (lA (ipName name)) expr))
        _ -> Left "implicit parameter binding"
    plainDecl decl =
      case decl of
        PDecl d -> Right d
        _ -> Left "implicit parameter binding mixed with other bindings"
    valBind (L l decl) =
      case decl of
        ValD _ bind -> Right (VbBind (L l bind))
        SigD _ sig -> Right (VbSig (L l sig))
        _ -> Left "declaration in a local binding group"

-- | The @where@ clause of a right-hand side. Without one GHC's parser gives
-- 'EmptyLocalBinds'.
whereBinds :: Maybe [PDecl] -> Either Text (LHsLocalBinds GhcPs)
whereBinds = maybe (Right (lA (EmptyLocalBinds noExtField))) localBinds

-- | The placeholder for the right-hand side of a punned record field. GHC's
-- parser gives it, and the renamer fills it in (see
-- 'GHC.Parser.PostProcess.placeHolderPunRhs').
punRdrName :: RdrName
punRdrName = mkRdrUnqual (mkVarOcc "pun-right-hand-side")

-- | The expression that GHC's parser puts where the renamer fills in one.
parsedNoExpr :: HsExpr GhcPs
parsedNoExpr = HsLit noExtField (HsString (SourceText "noExpr") (textHText "noExpr"))


------------------------------------------------------------------------
-- Characters

qualifiedSymbolTextParts :: Text -> Maybe (Text, Text)
qualifiedSymbolTextParts text =
  listToMaybe $
    reverse
      [ (qualifier, symbol)
      | (qualifier, rest) <- T.breakOnAll "." text,
        let symbol = T.drop 1 rest,
        isModulePathText qualifier,
        isSymbolicNameText symbol
      ]

isModulePathText :: Text -> Bool
isModulePathText text =
  case T.splitOn "." text of
    [] -> False
    segments -> all isModuleSegmentText segments

isModuleSegmentText :: Text -> Bool
isModuleSegmentText text =
  case T.uncons text of
    Just (char, rest) -> isConIdentifierStartChar char && T.all isIdentChar rest
    Nothing -> False

isIdentChar :: Char -> Bool
isIdentChar char = isIdentifierStartChar char || isIdentifierNumberChar char || char == '\''

isIdentifierStartChar :: Char -> Bool
isIdentifierStartChar char = char == '_' || generalCategory char == LowercaseLetter || isConIdentifierStartChar char

isConIdentifierStartChar :: Char -> Bool
isConIdentifierStartChar char = generalCategory char `elem` [UppercaseLetter, TitlecaseLetter]

isIdentifierNumberChar :: Char -> Bool
isIdentifierNumberChar char =
  generalCategory char
    `elem` [ DecimalNumber,
             LetterNumber,
             OtherNumber,
             NonSpacingMark,
             SpacingCombiningMark
           ]

isSymbolicNameText :: Text -> Bool
isSymbolicNameText text =
  case T.uncons text of
    Just (':', _) -> True
    Just (char, _) -> not (isIdentifierStartChar char || char == '\'')
    Nothing -> False

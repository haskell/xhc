{-# LANGUAGE GHC2021, ImplicitPrelude #-}
-- Vendored from aihc-parser 1d4e4eedbd7a8838efe2141a592fd91cc0e3eb54 (src-flat/Aihc/Parser/Internal/Flat/Module.hs) by utils/vendor-aihc-parser.sh,
-- and patched for xhc to build GHC's syntax tree (see "GHC.Parser.Aihc.Build").
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : GHC.Parser.Aihc.Internal.Flat.Module
-- Description : Modules, imports and exports for the flat parser
--
-- Ports of "GHC.Parser.Aihc.Internal.Module" and "GHC.Parser.Aihc.Internal.Import".
--
-- The two parsers fail on the same modules, and both continue after an error
-- in an import or a declaration. But they do not give the same errors: the
-- megaparsec parser continues at the next @;@, which can be in an inner block.
-- This parser continues at the next top-level item.
module GHC.Parser.Aihc.Internal.Flat.Module
  ( moduleParser,
  )
where

import Control.Monad (when)
import Data.Char (isUpper)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Hs
import GHC.Parser.Aihc.Build
import GHC.Parser.Aihc.Internal.Flat.Common
import GHC.Parser.Aihc.Internal.Flat.Decl (declParser)
import GHC.Parser.Aihc.Internal.Flat.Monad
import GHC.Parser.Aihc.Internal.Flat.Pattern (identifierUnqualifiedNameParser, operatorUnqualifiedNameParser)
import GHC.Parser.Aihc.Internal.Flat.Tokens (lexTokenKind, lexTokenSrcSpan)
import GHC.Parser.Aihc.Internal.Testing (LexTokenKind (..), opensModuleBlock)
import GHC.Parser.Aihc.Syntax (Extension (..), IEEntityNamespace (..), Pragma (..), PragmaType (..))
import GHC.Types.Name.Occurrence (isVarNameSpace, tcClsName, varName)
import GHC.Types.Name.Reader (RdrName, rdrNameSpace)
import GHC.Types.PkgQual (RawPkgQual (..))
import GHC.Types.SourceText (SourceText (..))
import GHC.Types.SrcLoc (SrcSpan)
import GHC.Types.UnresolvedImport (ImportDeclOrigin (..))

-- | 'GHC.Parser.Aihc.Internal.Module.moduleParser', with the errors in source
-- order. The module has the imports and the declarations that the parser could
-- read. An error in the module header stops the parser. For a module
-- without a header, the result leaves 'hsmodName' empty, as GHC's parser
-- does.
--
-- The megaparsec parser puts the pragmas before the first token aside.
-- It takes each LANGUAGE pragma of them. With a module header, the
-- @module@ token drops the other pragmas. Without a header, the other
-- pragmas are pragma declarations, unless the first token is @import@ or
-- @{@, which drops them.
--
-- A pragma that is a token for GHC is the first token of the module, as in
-- @{-# INLINE f #-}; f = 1@. See 'opensModuleBlock'. The module then has no
-- header, and its block opens at the pragma. The pragma is an item of the
-- block, and it is not one of the pragmas before the first token.
--
-- The first token can also be a @;@, as in @{-# FOO #-}; f = 1@. The module
-- then has no header, and its block opens at the @;@. A @;@ keeps the
-- pragmas.
moduleParser :: P ([ParseFailure], HsModule GhcPs)
moduleParser = do
  start <- tokIndex
  prelude <- leadingPragmas
  let otherPragmas = [(sp, p) | (sp, p) <- prelude, not (isLanguagePragma p)]
  env <- askEnv
  let first = start + length prelude
      firstTok = tokenAt env first
  skipToIndex first
  mHeader <- optionalModuleHeader
  let droppedPragmas =
        isJust mHeader
          || lexTokenKind firstTok == TkSpecialLBrace
          || lexTokenKind (tokenAt env (firstItemIndex env first)) == TkKeywordImport
  prefixDecls <-
    if droppedPragmas
      then pure []
      else traverse (uncurry pragmaDecl) otherPragmas
  (errs, (imports, decls), _explicitClose) <- moduleBlock $ do
    (importErrs, imports) <- recoverLeadingItems [] importDeclParser
    (allErrs, decls) <- recoverItems importErrs declParser
    pure (allErrs, (imports, decls))
  hsDecls <- either unsupported pure (ghcDecls (prefixDecls <> decls))
  let (name, exports) =
        case mHeader of
          Nothing -> (Nothing, Nothing)
          Just (nameSpan, modName, exportList) -> (Just (atSpan nameSpan (hsModName modName)), exportList)
      !hsmod =
        HsModule
          { hsmodExt =
              XModulePs
                { hsmodAnn = noAnn,
                  hsmodLayout = EpNoLayout,
                  hsmodDeprecMessage = Nothing,
                  hsmodHaddockModHeader = Nothing
                },
            hsmodName = name,
            hsmodExports = exports,
            hsmodImports = imports,
            hsmodDecls = groupBinds hsDecls
          }
  pure (errs, hsmod)
  where
    isLanguagePragma p =
      case pragmaType p of
        PragmaLanguage _ -> True
        _ -> False

    -- The index of the first token that is not a @;@ or a pragma. The last
    -- token is 'TkEOF', thus the search ends.
    firstItemIndex env j =
      case lexTokenKind (tokenAt env j) of
        TkSpecialSemicolon -> firstItemIndex env (j + 1)
        TkPragma _ -> firstItemIndex env (j + 1)
        _ -> j

-- | The pragma tokens at the index that do not open the block of the module,
-- with their spans.
leadingPragmas :: P [(SrcSpan, Pragma)]
leadingPragmas = do
  i <- tokIndex
  env <- askEnv
  let go j
        | j < envCount env,
          TkPragma p <- lexTokenKind (tokenAt env j),
          not (opensModuleBlock p) =
            (lexTokenSrcSpan (tokenAt env j), p) : go (j + 1)
        | otherwise = []
  pure (go i)

-- | The module header, if the next token starts one. The parser usually steps
-- over a pragma token. But no header can come after a pragma that opens the
-- block of the module.
optionalModuleHeader :: P (Maybe (SrcSpan, Text, Maybe [LIE GhcPs]))
optionalModuleHeader =
  peekRawTokenKind >>= \case
    Just (TkPragma _) -> pure Nothing
    _ -> optional moduleHeaderParser

-- | 'GHC.Parser.Aihc.Internal.Import.moduleHeaderParser': the span of the
-- header, the name of the module and the exports.
moduleHeaderParser :: P (SrcSpan, Text, Maybe [LIE GhcPs])
moduleHeaderParser = label "module header" $ withSpan $ do
  expectedTok TkKeywordModule
  name <- moduleNameParser
  mWarning <- optional warningPragmaParser
  exports <- optional exportSpecListParser
  expectedTok TkKeywordWhere
  when (isJust mWarning) (unsupported "module warning pragma")
  pure (\span' -> (span', name, exports))

-- | 'GHC.Parser.Aihc.Internal.Common.moduleNameParser'.
moduleNameParser :: P Text
moduleNameParser =
  label "module name" $ tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkConId ident | isModuleName ident -> Just ident
      TkQConId modName name ->
        let !full = modName <> "." <> name
         in if isModuleName full then Just full else Nothing
      _ -> Nothing

isModuleName :: Text -> Bool
isModuleName name =
  case T.uncons name of
    Just (c, _)
      | isUpper c ->
          let rest = T.dropWhile (/= '.') name
           in T.null rest || isModuleName (T.drop 1 rest)
    _ -> False

identifierNameParser :: P Name
identifierNameParser = label "name" $ tokenSatisfy identifierName

exportSpecListParser :: P [LIE GhcPs]
exportSpecListParser = parens (exportSpecParser `sepEndBy` expectedTok TkSpecialComma)

exportSpecParser :: P (LIE GhcPs)
exportSpecParser = label "export item" $
  withSpanAnn atSpan $
    withPragma warningPragma $ \mWarning -> do
      ie <- exportModuleParser <||> exportNameParser
      when (isJust mWarning) (unsupported "export warning pragma")
      pure ie

exportModuleParser :: P (IE GhcPs)
exportModuleParser = do
  expectedTok TkKeywordModule
  modName <- withSpanAnn atSpan (hsModName <$> moduleNameParser)
  pure (IEModuleContents (Nothing, noAnn) modName)

exportNameParser :: P (IE GhcPs)
exportNameParser = do
  namespace <- optional exportImportNamespaceParser
  name <- identifierNameParser <|> parens operatorNameParser
  members <- optional membersParser
  entity namespace name members

-- | An entity of an import or export list.
entity :: Maybe IEEntityNamespace -> Name -> Maybe MembersResult -> P (IE GhcPs)
entity namespace name members =
  case members of
    Just MembersAll -> thingAll namespace name
    Just (MembersList names) -> thingWith namespace name NoIEWildcard names
    Just (MembersListAll wildcardIndex names) -> thingWith namespace name (IEWildcard wildcardIndex) names
    Nothing -> thingAbs namespace name

-- | An entity without a list of subordinate names. GHC's parser makes it an
-- 'IEVar' if it has the @pattern@ keyword or its name is in a variable name
-- space, and an 'IEThingAbs' otherwise (see @export@ and
-- 'GHC.Parser.PostProcess.mkModuleImpExp').
thingAbs :: Maybe IEEntityNamespace -> Name -> P (IE GhcPs)
thingAbs ns name = do
  rdr <- ieRdrName ns name
  let wrapped = wrappedName ns name rdr
  pure $
    case ns of
      Just IEEntityNamespacePattern -> IEVar Nothing wrapped Nothing
      _
        | isVarNameSpace (rdrNameSpace rdr) -> IEVar Nothing wrapped Nothing
        | otherwise -> IEThingAbs Nothing wrapped Nothing

thingAll :: Maybe IEEntityNamespace -> Name -> P (IE GhcPs)
thingAll ns name = do
  wrapped <- thingName ns name
  pure (IEThingAll (IEThingAllExt Nothing noAnn noAnn noAnn) (NoNamespaceSpecifier noExtField) wrapped Nothing)

thingWith :: Maybe IEEntityNamespace -> Name -> IEWildcard -> [LIEWrappedName GhcPs] -> P (IE GhcPs)
thingWith ns name wildcard members = do
  wrapped <- thingName ns name
  pure (IEThingWith (Nothing, noAnn) wrapped wildcard members Nothing)

-- | The name of an entity with a list of subordinate names. GHC's parser
-- rejects one in a variable name space (see
-- 'GHC.Parser.PostProcess.mkModuleImpExp').
thingName :: Maybe IEEntityNamespace -> Name -> P (LIEWrappedName GhcPs)
thingName ns name = do
  rdr <- ieRdrName ns name
  case ns of
    Just IEEntityNamespacePattern -> unsupported "pattern synonym with a subordinate list"
    _
      | isVarNameSpace (rdrNameSpace rdr) -> unsupported "variable with a subordinate list"
      | otherwise -> pure (wrappedName ns name rdr)

wrappedName :: Maybe IEEntityNamespace -> Name -> RdrName -> LIEWrappedName GhcPs
wrappedName ns name rdr =
  atSpan (nameSourceSpan name) $
    case ns of
      Nothing -> IEName noExtField located
      Just IEEntityNamespaceType -> IEType noAnn located
      Just IEEntityNamespacePattern -> IEPattern noAnn located
      Just IEEntityNamespaceData -> IEData noAnn located
  where
    located = atSpan (nameSourceSpan name) rdr

-- | The reader name of an entity in an import or export list. Without a
-- keyword, GHC's parser reads a variable or variable operator in 'varName'
-- and a constructor or constructor operator in 'tcClsName' (@qcname@, and
-- Note [Type constructors in export list] in "GHC.Parser"). With @type@ the
-- name is in 'tcClsName' ('GHC.Parser.PostProcess.mkTypeImpExp'). With
-- @data@ or @pattern@ it is in its term-level name space (@qvarcon@ and
-- @qcon@).
ieRdrName :: Maybe IEEntityNamespace -> Name -> P RdrName
ieRdrName ns name =
  case ns of
    Nothing -> pure (rdrNameIn (plainNameSpace (nameType name)) name)
    Just IEEntityNamespaceType
      | isConsName name -> unsupported "type (:) in an import or export list"
      | otherwise -> pure (rdrNameIn tcClsName name)
    Just IEEntityNamespaceData -> pure (toRdrName name)
    Just IEEntityNamespacePattern -> pure (toRdrName name)
  where
    plainNameSpace nameType' =
      case nameType' of
        NameVarId -> varName
        NameVarSym -> varName
        NameConId -> tcClsName
        NameConSym -> tcClsName

data MembersResult
  = MembersAll
  | MembersList [LIEWrappedName GhcPs]
  | MembersListAll Int [LIEWrappedName GhcPs]

-- | 'GHC.Parser.Aihc.Internal.Import.membersParser'.
membersParser :: P MembersResult
membersParser =
  parens (parseDotDotFirst <|> parseMemberList <|> pure (MembersList []))
  where
    parseDotDotFirst = do
      expectedTok TkReservedDotDot
      optionalTok TkSpecialComma >>= \case
        False -> pure MembersAll
        True -> MembersListAll 0 <$> memberNameParser `sepBy` expectedTok TkSpecialComma

    parseMemberList = do
      firstMember <- memberNameParser
      parseMemberSegments [firstMember]

    parseMemberSegments members =
      optionalTok TkSpecialComma >>= \case
        False -> pure (MembersList members)
        True ->
          (expectedTok TkReservedDotDot *> parseWildcardTail members)
            <|> do
              nextMember <- memberNameParser
              parseMemberSegments (members <> [nextMember])

    parseWildcardTail members =
      optionalTok TkSpecialComma >>= \case
        False -> pure (MembersListAll (length members) members)
        True -> do
          trailingMembers <- memberNameParser `sepBy` expectedTok TkSpecialComma
          pure (MembersListAll (length members) (members <> trailingMembers))

    -- A subordinate name, with @type@ or @data@ before it.
    memberNameParser = do
      namespace <- optional bundledNamespaceParser
      name <- identifierNameParser <|> parens operatorNameParser
      rdr <- ieRdrName namespace name
      pure (wrappedName namespace name rdr)

-- | 'Text.Megaparsec.sepBy'.
sepBy :: P a -> P sep -> P [a]
sepBy p sep = sepBy1 p sep <|> pure []

isTypeName :: Name -> Bool
isTypeName name =
  case T.uncons (nameText name) of
    Just (c, _) -> isUpper c || c == ':'
    Nothing -> False

-- | 'GHC.Parser.Aihc.Internal.Import.importDeclParser'.
importDeclParser :: P (LImportDecl GhcPs)
importDeclParser = withSpan $ do
  expectedTok TkKeywordImport
  importedSafe <- optionalTok (TkVarId "safe")
  importedSource <- takePragma $ \p -> case pragmaType p of
    PragmaSource {} -> Just ()
    _ -> Nothing
  preQualified <- optionalTok (TkVarId "qualified")
  importedLevel <- optional importLevelParser
  importedPackage <- optional stringTextParser
  importedModule <- moduleNameParser
  postQualified <- nextTokenIs (TkVarId "qualified")
  when (preQualified && postQualified) $
    label "import declaration without duplicate 'qualified'" failHere
  _ <- optionalTok (TkVarId "qualified")
  importAlias <- optionalTokThen (TkVarId "as") moduleNameParser
  importSpec <- optional importSpecParser
  pure $ \span' ->
    atSpan span' $
      ImportDecl
        { ideclExt =
            XImportDeclPass
              { ideclAnn = noAnn,
                ideclSourceText = NoSourceText,
                ideclOrigin = UserWrittenImport
              },
          ideclName = atSpan span' (hsModName importedModule),
          ideclPkgQual = maybe NoRawPkgQual (RawPkgQual NoSourceText . textFS) importedPackage,
          ideclSource = if isJust importedSource then IsBoot else NotBoot,
          ideclLevelSpec = maybe NotLevelled LevelStylePre importedLevel,
          ideclSafe = importedSafe,
          ideclQualified =
            if postQualified
              then QualifiedPost
              else if preQualified then QualifiedPre else NotQualified,
          ideclAs = atSpan span' . hsModName <$> importAlias,
          ideclImportList = importSpec
        }

importLevelParser :: P ImportDeclLevel
importLevelParser =
  (ImportDeclQuote <$ varIdTok "quote")
    <|> (ImportDeclSplice <$ varIdTok "splice")

importSpecParser :: P (ImportListInterpretation, [LIE GhcPs])
importSpecParser = do
  isHiding <- optionalTok (TkVarId "hiding")
  items <- parens (importItemParser `sepEndBy` expectedTok TkSpecialComma)
  pure (if isHiding then EverythingBut else Exactly, items)

importItemParser :: P (LIE GhcPs)
importItemParser = label "import item" $
  withSpanAnn atSpan $ do
    namespace <- optional exportImportNamespaceParser
    itemName <- qualifyName Nothing <$> (identifierUnqualifiedNameParser <|> parens operatorUnqualifiedNameParser)
    let shouldTryMembers =
          case namespace of
            Just _ -> True
            Nothing -> isTypeName itemName
    members <- if shouldTryMembers then optional membersParser else pure Nothing
    entity namespace itemName members

exportImportNamespaceParser :: P IEEntityNamespace
exportImportNamespaceParser =
  (IEEntityNamespaceType <$ expectedTok TkKeywordType)
    <|> (IEEntityNamespaceData <$ expectedTok TkKeywordData)
    <|> patternNamespaceParser
  where
    patternNamespaceParser = do
      patSynEnabled <- isExtensionEnabled PatternSynonyms
      if patSynEnabled
        then IEEntityNamespacePattern <$ expectedTok TkKeywordPattern
        else failHere

-- | The keyword before a subordinate name, as the namespace of an entity.
bundledNamespaceParser :: P IEEntityNamespace
bundledNamespaceParser =
  (IEEntityNamespaceType <$ expectedTok TkKeywordType)
    <|> (IEEntityNamespaceData <$ expectedTok TkKeywordData)

{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The experimental aihc-parser front end (@-fparser=aihc@ and
-- @-fparser=compare@).
--
-- With @-fparser=aihc@ the driver parses a module with the vendored
-- aihc-parser ("GHC.Parser.Aihc.Flat"), which xhc has patched to build GHC's
-- syntax tree while it parses. It uses GHC's parser for the module when
-- aihc-parser reports an error (so that the user gets GHC's error message)
-- or when the module has syntax that aihc-parser cannot give to GHC yet.
-- @-v2@ shows the reason for each fallback.
--
-- With @-fparser=compare@ the driver parses each module with both parsers,
-- uses GHC's tree, and prints for each module whether the trees are the same,
-- ignoring source locations, exact-print annotations and source text.
module GHC.Driver.AihcParser
  ( aihcParseModule,
    aihcCompareModule,
  )
where

import GHC.Prelude

import GHC.Driver.DynFlags
import GHC.Driver.Session (FlagSpec (..), xFlags)
import GHC.Data.EnumSet qualified as EnumSet
import GHC.Data.FastString
import GHC.Data.StringBuffer (StringBuffer (..))
import GHC.Hs
import GHC.LanguageExtensions qualified as LangExt
import GHC.Data.Strict qualified as Strict
import GHC.Parser.Aihc.Flat qualified as Aihc
import GHC.Parser.Aihc.Syntax qualified as A
import GHC.Types.Name (Name, getOccFS)
import GHC.Types.Name.Occurrence (OccName, occNameFS, occNameSpace, pprNameSpaceBrief, isVarNameSpace, isDataConNameSpace, isTcClsNameSpace, isTvNameSpace)
import GHC.Types.Name.Reader (RdrName (..), rdrNameOcc)
import GHC.Types.SrcLoc
import GHC.Unit.Module (Module, ModuleName, moduleName, moduleNameFS)
import GHC.Utils.Error (putMsg, withTiming)
import GHC.Utils.Logger (Logger)
import GHC.Utils.Outputable
import Language.Haskell.Syntax.Text (HText, unpackHText)

import Control.Exception (evaluate)
import Data.ByteString.Internal qualified as BS
import Data.Char (isDigit, isSpace)
import Data.Data (Data, Typeable, cast, gmapQ, showConstr, toConstr, typeOf, typeRepArgs, typeRepTyCon, tyConModule, tyConName)
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

-- | Parse a module with aihc-parser. 'Left' gives the reason to use GHC's
-- parser instead. 'Right' gives the module and the source files of its line
-- pragmas.
--
-- With @-ddump-timings@ the steps show up as their own phases: decoding the
-- buffer and aihc-parser itself. The parser builds GHC's tree as it goes, and
-- it finds errors and unsupported syntax during the parse, so the phase
-- forces only the result's constructor.
aihcParseModule :: Logger -> DynFlags -> FilePath -> StringBuffer -> IO (Either String (Located (HsModule GhcPs), [FastString]))
aihcParseModule logger dflags src_filename buf = do
  source <- withTiming logger (text "aihc-parser: decode") (`seq` ()) (evaluate (bufferText buf))
  let config =
        Aihc.ParserConfig
          { Aihc.parserSourceName = src_filename,
            Aihc.parserExtensions = aihcExtensions dflags
          }
      -- GHC's parser gives the module an empty span at the start of the file.
      moduleSpan = srcLocSpan (mkSrcLoc (mkFastString src_filename) 1 1)
  parsed <- withTiming logger (text "aihc-parser: parse") (`seq` ()) $
    evaluate (Aihc.parseModule config (`xopt` dflags) source)
  pure $
    case parsed of
      Aihc.ModuleParsed hsmod -> Right (L moduleSpan hsmod, lineFiles source)
      Aihc.ModuleErrors ((sp, msg) : _) ->
        Left ("aihc-parser error at " ++ showSDocUnsafe (ppr (errorSpan sp)) ++ ": " ++ T.unpack msg)
      Aihc.ModuleErrors [] -> Left "aihc-parser error"
      Aihc.ModuleUnsupported what -> Left ("not supported yet: " ++ T.unpack what)

-- | Parse a module with aihc-parser too and print whether the tree is the
-- same as GHC's.
aihcCompareModule :: Logger -> DynFlags -> Module -> FilePath -> StringBuffer -> Located (HsModule GhcPs) -> IO ()
aihcCompareModule logger dflags this_mod src_filename buf ghcModule = do
  result <- aihcParseModule logger dflags src_filename buf
  let verdict =
        case result of
          Left reason -> text "fallback:" <+> text reason
          Right (aihcModule, _) ->
            case firstDifference (unLoc ghcModule) (unLoc aihcModule) of
              Nothing -> text "same"
              Just d -> text "differs" <+> d
  putMsg logger (text "aihc-parser" <+> ppr (moduleName this_mod) <> colon <+> verdict)

------------------------------------------------------------------------
-- Input

-- | The text of a buffer, from its current position. The buffer is UTF-8.
bufferText :: StringBuffer -> Text
bufferText (StringBuffer fp l c) = TE.decodeUtf8Lenient (BS.fromForeignPtr fp c (l - c))

-- | The GHC span of the span of an aihc-parser error.
errorSpan :: A.SourceSpan -> SrcSpan
errorSpan sp
  | A.sourceSpanStartLine sp <= 0 = noSrcSpan
  | otherwise =
      RealSrcSpan
        (mkRealSrcSpan (loc A.sourceSpanStartLine A.sourceSpanStartCol) (loc A.sourceSpanEndLine A.sourceSpanEndCol))
        (Strict.Just (BufSpan (BufPos (A.sourceSpanStartOffset sp)) (BufPos (A.sourceSpanEndOffset sp))))
  where
    file = mkFastString (T.unpack (A.sourceSpanSourceName sp))
    loc line col = mkRealSrcLoc file (line sp) (col sp)

-- | The files that @#line@ and @LINE@ pragmas name. GHC's driver uses them as
-- extra dependencies of the module.
lineFiles :: Text -> [FastString]
lineFiles = nub . mapMaybe lineFile . T.lines
  where
    lineFile line
      | Just rest <- T.stripPrefix "#" line = quoted (T.dropWhile isSpace (dropWord "line" (T.dropWhile isSpace rest)))
      | Just rest <- T.stripPrefix "{-# LINE" line = quoted (T.dropWhile isSpace rest)
      | otherwise = Nothing
    dropWord w t = maybe t id (T.stripPrefix w t)
    quoted t =
      let afterNumber = T.dropWhile isSpace (T.dropWhile isDigit t)
       in case T.uncons afterNumber of
            Just ('"', rest) | (file, _) <- T.breakOn "\"" rest, not (T.null file) -> Just (mkFastString (T.unpack file))
            _ -> Nothing

-- | The aihc-parser extensions of the language extensions that are on.
aihcExtensions :: DynFlags -> [A.Extension]
aihcExtensions dflags =
  mapMaybe (`Map.lookup` extensionMap) (EnumSet.toList (extensionFlags dflags))

extensionMap :: Map.Map LangExt.Extension A.Extension
extensionMap =
  Map.fromListWith (\_ first -> first)
    [ (flagSpecFlag spec, ext)
    | spec <- xFlags,
      Just ext <- [A.parseExtensionName (T.pack (flagSpecName spec))]
    ]

------------------------------------------------------------------------
-- Comparison

data SomeData = forall d. Data d => SomeData d

-- | Types that carry only locations, exact-print annotations or source text.
annotationTyCons :: [String]
annotationTyCons =
  [ "EpAnn", "EpaLocation'", "EpToken", "EpUniToken", "EpLayout", "EpAnnComments"
  , "AnnSortKey", "SourceText", "SrcSpan", "RealSrcSpan", "BufSpan", "EpaComment"
  , "NoCommentsLocation", "EpLinearArrow", "EpArrow", "EpArrowOrColon", "TokenLocation", "LayoutInfo"
  ]

isAnnotation :: forall a. Data a => a -> Bool
isAnnotation x = go (typeOf x)
  where
    go rep =
      let tc = typeRepTyCon rep
          name = tyConName tc
       in name `elem` annotationTyCons
            || tyConModule tc == "GHC.Parser.Annotation"
            || take 2 name == "Ep"
            || (take 3 name == "Ann" && name `notElem` ["AnnDecl", "AnnProvenance"])
            || (isWrapper name && not (null (typeRepArgs rep)) && all go (typeRepArgs rep))
    isWrapper name = name `elem` ["List", "[]", "Maybe", "NonEmpty", "Either"] || take 5 name == "Tuple" || take 2 name == "(,"

-- | The first place where two parsed modules differ, ignoring locations,
-- annotations and source text.
firstDifference :: HsModule GhcPs -> HsModule GhcPs -> Maybe SDoc
firstDifference = diff noSrcSpan []
  where
    diff :: forall a. Data a => SrcSpan -> [String] -> a -> a -> Maybe SDoc
    diff loc path x y
      | Just (L l a, L _ b) <- castPair @(LocatedA (HsExpr GhcPs)) x y = diff (pick (locA l)) path a b
      | Just (L l a, L _ b) <- castPair @(LocatedA (HsDecl GhcPs)) x y = diff (pick (locA l)) path a b
      | Just (L l a, L _ b) <- castPair @(LocatedA (Pat GhcPs)) x y = diff (pick (locA l)) path a b
      | Just (L l a, L _ b) <- castPair @(LocatedA (HsType GhcPs)) x y = diff (pick (locA l)) path a b
      | Just (L l a, L _ b) <- castPair @(LocatedA (IE GhcPs)) x y = diff (pick (locA l)) path a b
      | Just (L l a, L _ b) <- castPair @(LocatedA (ImportDecl GhcPs)) x y = diff (pick (locA l)) path a b
      | Just (L l a, L _ b) <- castPair @(LocatedN RdrName) x y = diff (pick (locA l)) path a b
      | isAnnotation x = Nothing
      | Just a <- cast x :: Maybe FastString, Just b <- cast y = leaf (a == b) (ftext a) (ftext b)
      | Just a <- cast x :: Maybe HText, Just b <- cast y = leaf (a == b) (text (unpackHText a)) (text (unpackHText b))
      | Just a <- cast x :: Maybe RdrName, Just b <- cast y = leaf (rdrKey a == rdrKey b) (pprRdr a) (pprRdr b)
      | Just a <- cast x :: Maybe OccName, Just b <- cast y = leaf (occKey a == occKey b) (pprOcc a) (pprOcc b)
      | Just a <- cast x :: Maybe ModuleName, Just b <- cast y = leaf (a == b) (ppr a) (ppr b)
      | Just (a, b) <- castPair @Name x y = leaf (getOccFS a == getOccFS b) (ppr a) (ppr b)
      | showConstr (toConstr x) /= showConstr (toConstr y) =
          report (text (showConstr (toConstr x))) (text (showConstr (toConstr y)))
      | otherwise =
          let path' = showConstr (toConstr x) : path
           in firstJust (zipWith (child loc path') (gmapQ SomeData x) (gmapQ SomeData y))
      where
        pick l = if isGoodSrcSpan l then l else loc
        leaf same a b = if same then Nothing else report a b
        report a b =
          Just $
            ppr loc <> colon
              <+> text (concatMap (++ "/") (reverse (take 6 path)))
              <+> text "GHC:" <+> a <+> text "aihc:" <+> b

    child :: SrcSpan -> [String] -> SomeData -> SomeData -> Maybe SDoc
    child loc path (SomeData a) (SomeData b) =
      case cast b of
        Just b' -> diff loc path a b'
        Nothing -> Just (ppr loc <> colon <+> text "different types at" <+> text (concat (reverse path)))

    castPair :: forall t b. (Typeable t, Typeable b) => b -> b -> Maybe (t, t)
    castPair x y = (,) <$> cast x <*> cast y

    firstJust = foldr (\m r -> maybe r Just m) Nothing

    pprOcc o = ppr o <+> parens (pprNameSpaceBrief (occNameSpace o))
    pprRdr r = ppr r <+> parens (pprNameSpaceBrief (occNameSpace (rdrNameOcc r)))

    occKey o = (occNameFS o, nameSpaceKey o)
    nameSpaceKey o
      | isVarNameSpace (occNameSpace o) = 0 :: Int
      | isDataConNameSpace (occNameSpace o) = 1
      | isTcClsNameSpace (occNameSpace o) = 2
      | isTvNameSpace (occNameSpace o) = 3
      | otherwise = 4
    rdrKey r =
      case r of
        Unqual o -> (Nothing, occKey o)
        Qual m o -> (Just (moduleNameFS m), occKey o)
        Orig m o -> (Just (moduleNameFS (moduleName m)), occKey o)
        Exact _ -> (Nothing, (occNameFS (rdrNameOcc r), 5))

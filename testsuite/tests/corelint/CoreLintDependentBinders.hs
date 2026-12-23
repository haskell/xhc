module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (catMaybes)
import GHC (InteractiveImport (IIDecl), getSessionDynFlags, lookupName,
            parseImportDecl, parseName, runGhc, setContext, setSessionDynFlags)
import GHC.Core.Lint (lintExpr, lintScopedDictionaryType)
import GHC.Core.Predicate (mkNomEqPred)
import GHC.Core.TyCo.Rep (Coercion (..),
                         Type (..), UnivCoProvenance (..))
import GHC.Driver.Config.Core.Lint (initLintConfig)
import GHC.Plugins
import GHC.Types.TyThing (TyThing (ATyCon, AnId))
import GHC.Types.Unique (mkUniqueGrimilyWithTag)
import System.Environment (getArgs)

main :: IO ()
main = do
    [libdir] <- getArgs
    runGhc (Just libdir) $ do
        flags <- getSessionDynFlags
        _ <- setSessionDynFlags flags
        imports <- traverse parseImportDecl ["import Prelude", "import Data.Proxy"]
        setContext (map IIDecl imports)
        proxyNames <- parseName "Proxy"
        proxies <- traverse lookupName (NE.toList proxyNames)
        [proxy] <- pure [tc | Just (ATyCon tc) <- proxies]
        enumName <- NE.head <$> parseName "Enum"
        Just (ATyCon enum) <- lookupName enumName
        succName <- NE.head <$> parseName "succ"
        Just (AnId method) <- lookupName succName
        liftIO $ do
            let unique = mkUniqueGrimilyWithTag 'L'
                local i name = mkSysLocal (fsLit name) (unique i) ManyTy
                tv i name = mkTyVar (mkSystemName (unique i) (mkTyVarOcc name))
                val = local 1 "value" boolTy
                dict = local 2 "dictionary" (mkTyConApp enum [boolTy])
                predKind = tv 3 "pred" constraintKind
                evidence = tv 4 "evidence" (mkTyVarTy predKind)
                telescope =
                    [ mkNamedTyConBinder coreTyLamForAllTyFlag predKind
                    , mkAnonTyConBinder evidence
                    ]
                rawIndexFamily = mkFamilyTyCon
                    (mkSystemName (unique 5) (mkTcOcc "EvidenceIndex"))
                    (mkTyConKindWithMatchability unmatchableDataConTy telescope liftedTypeKind)
                    telescope 2 liftedTypeKind Nothing OpenTypeFamilyTyCon Nothing NotInjective
                raw = DepDictTy dict (mkTyConApp rawIndexFamily [varType dict, TermVarTy dict])
                selector = ClassAppTy method [boolTy] (TermVarTy dict) (TermVarTy val) boolTy
                wrongDict = setIdType dict (mkTyConApp enum [intTy])
                forged = ClassAppTy method [boolTy] (TermVarTy wrongDict) (TermVarTy val) boolTy
                result = mkTyConApp proxy [boolTy, selector]
                scoped = DepDictTy dict result
                scopedLint vars = lintScopedDictionaryType (initLintConfig flags vars)
                lint vars = lintExpr (initLintConfig flags vars)
                lintCo vars = lint vars . Coercion

                funType = mkVisFunTyManyU boolTy boolTy
                reprArrow = SubCo (Refl funType)
                project field = SelCo (SelFun field) reprArrow

                depTy = DepFunTy DepFunInvisible val boolTy
                depCo = DepFunCo DepFunInvisible DepFunInvisible val MRefl (Refl boolTy)
                dictionaryBinder = DepFunCo DepFunInvisible DepFunInvisible dict MRefl (Refl boolTy)
                domain = MCo (mkUnivCo (PluginProv "Core Lint fixture") [] Nominal boolTy (varType dict))
                dictionaryDomain = DepFunCo DepFunInvisible DepFunInvisible val domain (Refl boolTy)

                a = tv 6 "a" liftedTypeKind
                forallTy = mkTyCoForAllTy unmatchableDataConTy a coreTyLamForAllTyFlag (mkTyVarTy a)
                predTy = mkNomEqPred liftedTypeKind liftedTypeKind
                proof = mkCoVar (mkSystemName (unique 7) (mkVarOcc "proof")) predTy
                proofForall = ForAllCo proof coreTyLamForAllTyFlag coreTyLamForAllTyFlag
                    (Refl unmatchableDataConTy) MRefl (Refl (CastTy boolTy (CoVarCo proof)))
                proofTy = CoercionTy (Refl liftedTypeKind)
                -- A raw cast can have the expected kind without being a proof.
                wrappedProofTy = CastTy proofTy (Refl predTy)

                explicit = ExistsTy ExplicitExists a (mkTyVarTy a)
                implicit = ExistsTy ImplicitExists a (mkTyVarTy a)
                true = Var trueDataConId
                witness = tv 8 "witness" liftedTypeKind
                payload = local 9 "payload" (mkTyVarTy witness)
                consume = local 10 "consume" (mkVisFunTyManyU explicit boolTy)
                open package = Unpack witness payload package true

                reports =
                    [ ("raw dictionary index", Just "Invalid runtime index", scopedLint [] raw)
                    , ("exact scoped selector", Nothing, scopedLint [val] scoped)
                    , ("escaped selector dictionary", Just "Invalid scoped class selector application", scopedLint [val] result)
                    , ("forged selector dictionary", Just "Invalid scoped class selector application",
                        scopedLint [val] (DepDictTy dict (mkTyConApp proxy [boolTy, forged])))
                    , ("representational domain projection", Nothing, lintCo [] (project SelArg))
                    , ("representational domain forced to nominal", Just "Role incompatibility", lintCo [] (SubCo (project SelArg)))
                    , ("representational range forced to nominal", Just "Role incompatibility", lintCo [] (SubCo (project SelRes)))
                    , ("nominal multiplicity projection", Nothing, lintCo [] (SubCo (project SelMult)))
                    , ("nominal matchability projection", Nothing, lintCo [] (SubCo (project SelMatch)))
                    , ("retained coercion", Nothing, lintCo [] depCo)
                    , ("retained coercion with dictionary binder", Just "Invalid retained coercion binder", lintCo [] dictionaryBinder)
                    , ("retained coercion with dictionary domain", Just "Unsupported retained domain conversion", lintCo [] dictionaryDomain)
                    , ("nominal forall application", Nothing, lintCo [] (InstCo (Refl forallTy) (Refl boolTy)))
                    , ("representational forall argument", Just "Role incompatibility", lintCo [] (InstCo (Refl forallTy) (SubCo (Refl boolTy))))
                    , ("out-of-scope forall argument", Just "is out of scope", lintCo [] (InstCo (Refl forallTy) (Refl (mkTyVarTy witness))))
                    , ("retained arrow application", Just "Bad argument of inst", lintCo [val] (InstCo (Refl depTy) (Refl (TermVarTy val))))
                    , ("dictionary arrow application", Just "Bad argument of inst", lintCo [] (InstCo (Refl (DepDictTy dict boolTy)) (Refl boolTy)))
                    , ("coercion forall proof", Nothing, lintCo [] (InstCo proofForall (Refl proofTy)))
                    , ("coercion forall with type argument", Just "InstCo expects a coercion argument", lintCo [] (InstCo proofForall (Refl wrappedProofTy)))
                    , ("explicit package", Nothing, lint [] (open (Pack explicit boolTy true)))
                    , ("implicit package", Nothing, lint [] (open (Pack implicit boolTy true)))
                    , ("mixed package flags", Just "Application error in expression", lint [consume] (App (Var consume) (Pack implicit boolTy true)))
                    , ("escaping package witness", Just "Unpack binder escapes its scope",
                        lint [] (Unpack witness payload (Pack explicit boolTy true) (Var payload)))
                    ]
                failure (label, expected, actual) = case (expected, actual) of
                    (Nothing, Nothing) -> Nothing
                    (Just message, Just errs)
                        | isInfixOf message (showSDocUnsafe (ppr errs)) -> Nothing
                    _ -> Just (label ++ ": expected " ++ show expected ++ ", got " ++ showSDocUnsafe (ppr actual))
                failures = catMaybes (map failure reports)
            unless (null failures) (fail (unlines failures))
            putStrLn "Checked dependent binders and coercions"

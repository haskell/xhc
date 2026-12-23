-- An equality is evidence for a logical proof only if a matched constructor stores it.
-- See Note [Matched equalities as logical evidence] in GHC.Core.Termination.
module Main (main) where

import Control.Monad (forM_)
import Data.List (isInfixOf)
import Data.Maybe (fromJust)
import GHC (CoreModule (..), compileToCoreModule, getSessionDynFlags, runGhc, setSessionDynFlags)
import GHC.Builtin.WiredIn.Types (boolTy, eqTyCon, listTyCon, manyDataConTy, matchableDataConTy, promotedTrueDataCon, unmatchableDataConTy)
import GHC.Core (Alt (..), AltCon (..), Bind (..), CoreExpr, Expr (..), flattenBinds, mkApps)
import GHC.Core.Class (classSCSelIds)
import GHC.Core.Coercion (Role (Nominal), coVarLType, coercionType, mkAppCo, mkCoVarCo, mkNomReflCo, mkSelCo, mkSubCo, mkSymCo, mkTransCo, mkTyConAppCo, mkUnivCo)
import GHC.Core.DataCon (DataCon, dataConWrapId, promoteDataCon)
import GHC.Core.Lint (lintExpr)
import GHC.Core.TyCo.Compare (eqType)
import GHC.Core.TyCo.Rep (CoSel (SelTyCon), Coercion, UnivCoProvenance (PluginProv))
import GHC.Core.TyCon (TyCon, tyConClass_maybe, tyConDataCons)
import GHC.Core.Type (Type, liftedTypeKind, mkAppTy, mkFunTy, mkTyConApp, mkTyConTy, mkTyVarTy, splitTyConApp_maybe, typeKind)
import GHC.Core.Utils (dataConRepInstPat)
import GHC.Data.Bag (bagToList)
import GHC.Data.FastString (fsLit)
import GHC.Driver.Config.Core.Lint (initLintConfig)
import GHC.Types.Id (Id, idType, mkLocalCoVar, mkSysLocal)
import GHC.Types.Name (getOccString, mkSystemName, mkTyVarOcc)
import GHC.Types.TypeEnv (typeEnvTyCons)
import GHC.Types.Unique (mkUniqueIntGrimily)
import GHC.Types.Var (CoVar, FunTyFlag (..), mkTyVar, varName)
import GHC.Utils.Outputable (showSDocUnsafe)
import System.Environment (getArgs)

main :: IO ()
main = do
    [libdir] <- getArgs
    (flags, core) <- runGhc (Just libdir) $ do
        _ <- getSessionDynFlags >>= setSessionDynFlags
        (,) <$> getSessionDynFlags <*> compileToCoreModule "LogicalMatchedEqualityData.hs"
    let tycon name = head [tc | tc <- typeEnvTyCons (cm_types core), getOccString tc == name]
        headOf name = fst (fromJust (splitTyConApp_maybe (head [idType v | (v, _) <- flattenBinds (cm_binds core), getOccString v == name])))
        onlyCon tc = head (tyConDataCons tc) :: DataCon
        equality = headOf "honest" :: TyCon

        a = mkTyVar (mkSystemName (mkUniqueIntGrimily 1) (mkTyVarOcc "a")) boolTy
        aTy = mkTyVarTy a
        true = mkTyConTy promotedTrueDataCon
        local n ty = mkSysLocal (fsLit "v") (mkUniqueIntGrimily n) manyDataConTy ty :: Id
        proposition r = mkTyConApp equality [boolTy, aTy, r] :: Type
        goal = proposition true
        arrow flag = mkFunTy flag unmatchableDataConTy manyDataConTy goal goal

        logical = local 2 (arrow FTF_Logical)
        ordinary = local 3 (arrow FTF_T_T)
        matched = local 4 (mkTyConApp (tycon "IsTrue") [aTy])
        context = local 5 (mkTyConApp (tycon "Context") [aTy])
        unsafeProof = local 6 (mkTyConApp (headOf "unsafe") [boolTy, aTy, true])
        dictionary = local 7 (mkTyConApp eqTyCon [boolTy, aTy, true])
        scope = [logical, ordinary, matched, context, unsafeProof, dictionary] ++ projected

        -- Equalities between two applied types. Each one comes from a match on an argument.
        tyvar n name kind = mkTyVar (mkSystemName (mkUniqueIntGrimily n) (mkTyVarOcc name)) kind
        fun arg res = mkFunTy FTF_T_T matchableDataConTy manyDataConTy arg res
        constructors = fun liftedTypeKind liftedTypeKind
        k = tyvar 10 "k" liftedTypeKind
        x = tyvar 11 "x" (mkTyVarTy k)
        y = tyvar 12 "y" (mkTyVarTy k)
        t = tyvar 13 "t" constructors
        g = tyvar 14 "g" (fun constructors boolTy)
        h = tyvar 15 "h" (fun (mkTyVarTy k) boolTy)
        u = tyvar 16 "u" (fun (mkTyConTy (tycon "Box")) boolTy)
        tyvars = [a, k, x, y, t, g, h, u]
        list = mkTyConTy listTyCon
        apply name ty = mkTyConApp (tycon name) [ty]
        -- The arrow in the field of B can have each matchability, so B has one more argument.
        boxed ty = mkTyConApp (promoteDataCon (onlyCon (tycon "Box"))) [matchableDataConTy, ty]
        equal lhs rhs = mkTyConApp equality [typeKind lhs, lhs, rhs]
        sides@[part, nest, app, box, poly, at_t, at_list, at_x, at_y, at_box, at_list_box] =
            [ (apply "Part" aTy, apply "Part" true)
            , (apply "Nest" (apply "Part" aTy), apply "Nest" (apply "Part" true))
            , (apply "App" (mkTyVarTy t), apply "App" list)
            , (apply "Boxed" (boxed (mkTyVarTy t)), apply "Boxed" (boxed list))
            , (mkTyConApp (tycon "Poly") [mkTyVarTy k, mkTyVarTy x], mkTyConApp (tycon "Poly") [mkTyVarTy k, mkTyVarTy y])
            , (aTy, mkAppTy (mkTyVarTy g) (mkTyVarTy t)), (mkAppTy (mkTyVarTy g) list, true)
            , (aTy, mkAppTy (mkTyVarTy h) (mkTyVarTy x)), (mkAppTy (mkTyVarTy h) (mkTyVarTy y), true)
            , (aTy, mkAppTy (mkTyVarTy u) (boxed (mkTyVarTy t))), (mkAppTy (mkTyVarTy u) (boxed list), true) ]
        projected = [local n (uncurry equal s) | (n, s) <- zip [20 ..] sides]
        argument s = head [v | (v, s') <- zip projected sides, uncurry equal s' `eqType` uncurry equal s]

        -- Match on the argument with this equality. The continuation gets the coercion from left to right.
        open n s@(lhs, rhs) body = match n (argument s) equality [typeKind lhs, lhs, rhs] $ \[co] ->
            body (if coVarLType co `eqType` lhs then mkCoVarCo co else mkSymCo (mkCoVarCo co))
        component i = mkSelCo (SelTyCon i Nominal)
        -- a ~ function left ~ function right ~ True
        under function step (before, after) f = open 400 before $ \co1 -> open 500 after $ \co2 ->
            App f (proof (co1 `mkTransCo` (mkAppCo (mkNomReflCo (mkTyVarTy function)) step `mkTransCo` co2)))

        -- Refl :: a :~: a, converted with a nominal coercion a ~# True.
        proof :: Coercion -> CoreExpr
        proof co = Cast (mkApps (Var (dataConWrapId (onlyCon equality))) [Type boolTy, Type aTy])
            (mkSubCo (mkTyConAppCo Nominal equality [mkNomReflCo boolTy, mkNomReflCo aTy, co]))

        -- A case with one constructor. The continuation gets the fields.
        match :: Int -> Id -> TyCon -> [Type] -> ([Id] -> CoreExpr) -> CoreExpr
        match n v tc args body =
            let (_, fields) = dataConRepInstPat (map mkUniqueIntGrimily [n ..]) manyDataConTy (onlyCon tc) args
             in Case (Var v) (local (n + 50) (idType v)) goal [Alt (DataAlt (onlyCon tc)) fields (body fields)]

        -- The equality of a dictionary, by superclass selection.
        select :: CoVar -> Id -> CoreExpr -> CoreExpr
        select co d body = Case (mkApps (Var selector) [Type boolTy, Type aTy, Type true, Var d]) co goal [Alt DEFAULT [] body]
        selector = head (classSCSelIds (fromJust (tyConClass_maybe eqTyCon)))

        onMatch n body = match n matched (tycon "IsTrue") [aTy] (\[co] -> body co)
        named n co = mkLocalCoVar (varName (local n boolTy)) (coercionType co)
        alias n co body = let v = named n co in Let (NonRec v (Coercion co)) (body v)
        plugin = mkUnivCo (PluginProv "forged") [] Nominal aTy true

        -- Each program is a function of the callee.
        accepted =
            [ ("a matched equality", \f -> onMatch 100 (\co -> App f (proof (mkCoVarCo co))))
            , ("an alias", \f -> onMatch 100 (\co ->
                alias 200 (mkSymCo (mkCoVarCo co)) (\v -> App f (proof (mkSymCo (mkCoVarCo v))))))
            , ("an alias of an alias", \f -> onMatch 100 (\co ->
                alias 200 (mkSymCo (mkCoVarCo co)) (\v ->
                    alias 201 (mkSymCo (mkCoVarCo v)) (\w -> App f (proof (mkCoVarCo w))))))
            , ("a part of an equality", \f -> open 100 part (\co -> App f (proof (component 0 co))))
              -- The first step gives two types, the second step gives two values of Bool.
            , ("a part of a part", \f -> open 100 nest (\co -> App f (proof (component 0 (component 0 co)))))
            ]
        dictionaryCo = named 300 plugin
        rejected =
            [ ("a dictionary", \f -> select dictionaryCo dictionary (App f (proof (mkCoVarCo dictionaryCo))))
            , ("a match on a dictionary", \f -> match 100 dictionary eqTyCon [boolTy, aTy, true]
                (\[co] -> App f (proof (mkCoVarCo co))))
            , ("a constructor with a context", \f -> match 100 context (tycon "Context") [aTy]
                (\[d] -> select dictionaryCo d (App f (proof (mkCoVarCo dictionaryCo)))))
            , ("an unsafe equality", \f -> match 100 unsafeProof (headOf "unsafe") [boolTy, aTy, true]
                (\[co] -> App f (proof (toGoal co))))
            , ("a plugin coercion", \f -> App f (proof plugin))
            , ("an alias of a plugin coercion", \f -> onMatch 100 (\_ ->
                alias 200 plugin (\v -> App f (proof (mkCoVarCo v)))))
            , ("an alias of a dictionary", \f -> select dictionaryCo dictionary
                (alias 200 (mkSymCo (mkCoVarCo dictionaryCo)) (\v -> App f (proof (mkSymCo (mkCoVarCo v))))))
            , ("a type constructor from an equality", \f -> open 100 app (\co ->
                under g (component 0 co) (at_t, at_list) f))
            , ("a type constructor from a data kind", \f -> open 100 box (\co ->
                under g (component 1 (component 0 co)) (at_t, at_list) f))
              -- The kind Box shows no arrow. But a function of a Box can open it.
            , ("a box with a type constructor", \f -> open 100 box (\co ->
                under u (component 0 co) (at_box, at_list_box) f))
            , ("a part with a variable kind", \f -> open 100 poly (\co ->
                under h (component 1 co) (at_x, at_y) f))
              -- The inner binder has the name of the matched equality.
            , ("a binder that shadows a matched equality", \f -> onMatch 100 (\co ->
                select co dictionary (App f (proof (mkCoVarCo co)))))
            ]
        -- The constructor can store either orientation.
        toGoal co
            | coVarLType co `eqType` aTy = mkCoVarCo co
            | otherwise = mkSymCo (mkCoVarCo co)

        errors program = maybe [] (map showSDocUnsafe . bagToList)
            (lintExpr (initLintConfig flags (tyvars ++ scope)) program)
        refusal = "Logical argument requires a finite constructor value"

    forM_ (accepted ++ rejected) $ \(label, program) -> case errors (program (Var ordinary)) of
        [] -> pure ()
        errs -> fail (unlines (("This Core is not valid with an ordinary arrow: " ++ label) : errs))
    forM_ accepted $ \(label, program) -> case errors (program (Var logical)) of
        [] -> pure ()
        errs -> fail (unlines (("Lint rejected " ++ label) : errs))
    forM_ rejected $ \(label, program) -> case errors (program (Var logical)) of
        errs@(_ : _) | all (refusal `isInfixOf`) errs -> pure ()
        errs -> fail (unlines (("Lint did not refuse " ++ label) : errs))
    putStrLn "matched equalities"

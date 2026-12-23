{-# LANGUAGE DeriveAnyClass #-}

-- | Adds cost-centers to call sites selected with the @-fprof-caller=...@
-- flag.
module GHC.Core.Opt.CallerCC
    ( addCallerCostCentres
    , CallerCcFilter(..)
    , NamePattern(..)
    , parseCallerCcFilter
    ) where

import Data.Maybe

import Control.Applicative
import GHC.Utils.Monad.StrictState
import Control.Monad

import GHC.Prelude
import GHC.Utils.Outputable as Outputable
import GHC.Driver.DynFlags
import GHC.Types.CostCentre
import GHC.Types.CostCentre.State
import GHC.Types.Name hiding (varName)
import GHC.Types.Tickish
import GHC.Unit.Module.ModGuts
import GHC.Types.SrcLoc
import GHC.Types.Var
import GHC.Unit.Types
import GHC.Data.FastString
import GHC.Core
import GHC.Core.Dependent ( mayHaveNativeDepFunType )
import GHC.Core.Opt.Monad
import GHC.Core.Opt.CallerCC.Types
import GHC.Core.Predicate ( isDictTy )
import GHC.Core.TyCo.Rep ( Type(DepDictTy, DepFunTy, FunTy, ft_res) )
import GHC.Core.Type ( coreFullView, isNativeClassDictionaryId )
import GHC.Core.Utils ( applyTypeToArgs, exprType, isVacuousRetainedBinder )


addCallerCostCentres :: ModGuts -> CoreM ModGuts
addCallerCostCentres guts = do
  dflags <- getDynFlags
  let filters = callerCcFilters dflags
  let env :: Env
      env = Env
        { thisModule = mg_module guts
        , ccState = newCostCentreState
        , countEntries = gopt Opt_ProfCountEntries dflags
        , revParents = []
        , filters = filters
        , inRetainedOperand = False
        }
  let guts' = guts { mg_binds = doCoreProgram env (mg_binds guts)
                   }
  return guts'

doCoreProgram :: Env -> CoreProgram -> CoreProgram
doCoreProgram env binds = flip evalState newCostCentreState $ do
    mapM (doBind env) binds

doBind :: Env -> CoreBind -> M CoreBind
doBind env (NonRec b rhs) = NonRec b <$> doExpr (addParent b env) rhs
doBind env (Rec bs) = Rec <$> mapM doPair bs
  where
    doPair (b,rhs) = (b,) <$> doExpr (addParent b env) rhs

doExpr :: Env -> CoreExpr -> M CoreExpr
doExpr env e@(Var v)
  | inRetainedOperand env && (isNativeClassDictionaryId v || isDictTy (varType v))
  = pure e
  | needsCallSiteCostCentre env v = wrapWithCallerCC env v e
  | otherwise = pure e
doExpr _env e@(Lit _)       = pure e
doExpr env app@(App f x)
  | inRetainedOperand env = do
      let (head_e, args) = collectArgs app
          do_retained_arg arg
            | isTyCoArg arg = pure arg
            | isDictTy (exprType arg) = pure arg
            | otherwise = doExpr env arg
      args' <- mapM do_retained_arg args
      let app' = mkApps head_e args'
      case head_e of
        Var v | needsCallSiteCostCentre env v -> wrapWithCallerCC env v app'
        _ -> pure app'
  | (fun, args) <- collectArgs app
  , let fun_ty = exprType fun
  , mayHaveNativeDepFunType fun_ty = do
      fun' <- doExpr env fun
      do_dep_spine fun_ty fun' args
  | otherwise = App <$> doExpr env f <*> doExpr env x
  where
    do_dep_spine _ acc [] = pure acc
    do_dep_spine ty acc (arg : rest) = case arg of
      Type{}     -> next (App acc arg) arg
      Coercion{} -> next (App acc arg) arg
      _ -> case coreFullView ty of
        DepDictTy{} ->
          -- DepDictTy requires a bare dictionary Var; never wrap it in a Tick.
          next (App acc arg) arg
        DepFunTy _ b body
          | not (isVacuousRetainedBinder b body) -> do
              arg' <- doExpr (env { inRetainedOperand = True }) arg
              next (App acc arg') arg'
        FunTy{ft_res = res} -> do
          arg' <- doExpr env arg
          case rest of
            [] -> pure (App acc arg')
            _  -> do_dep_spine res (App acc arg') rest
        _ -> do
          arg' <- doExpr env arg
          next (App acc arg') arg'
      where
        next acc' arg' = case rest of
          [] -> pure acc'
          _  -> do_dep_spine (applyTypeToArgs ty [arg']) acc' rest
doExpr env (Lam b x)        = Lam b <$> doExpr env x
doExpr env (Let b rhs)      = Let <$> doBind env b <*> doExpr env rhs
doExpr env (Case scrut b ty alts) =
    Case <$> doExpr scrut_env scrut <*> pure b <*> pure ty <*> mapM doAlt alts
  where
    is_proof_case = any (\a -> isNativeIndexAlt a || isNativeIndexAliasAlt a) alts
    scrut_env | is_proof_case = env { inRetainedOperand = True }
              | otherwise     = env
    doAlt (Alt con bs rhs)  = Alt con bs <$> doExpr env rhs
doExpr env (Cast expr co)   = Cast <$> doExpr env expr <*> pure co
doExpr env (Tick t e)       = Tick t <$> doExpr env e
doExpr env (Pack s w payload) = Pack s w <$> doExpr env payload
doExpr env (Unpack w p pkg body) = Unpack w p <$> doExpr env pkg <*> doExpr env body
doExpr _env e@(Type _)      = pure e
doExpr _env e@(Coercion _)  = pure e

wrapWithCallerCC :: Env -> Id -> CoreExpr -> M CoreExpr
wrapWithCallerCC env v e = do
  let nameDoc :: SDoc
      nameDoc = withUserStyle alwaysQualify DefaultDepth $
        hcat (punctuate dot (map ppr (parents env))) <> parens (text "calling:" <> ppr v)

      ccName :: CcName
      ccName = mkFastString $ renderWithContext defaultSDocContext nameDoc
  ccIdx <- getCCIndex' ccName
  let count = countEntries env
      span = case revParents env of
        top:_ -> nameSrcSpan $ varName top
        _     -> noSrcSpan
      cc = NormalCC (mkExprCCFlavour ccIdx) ccName (thisModule env) span
      tick :: CoreTickish
      tick = ProfNote cc count True
  pure $ Tick tick e

type M = State CostCentreState

getCCIndex' :: FastString -> M CostCentreIndex
getCCIndex' name = state (getCCIndex name)

data Env = Env
  { thisModule  :: Module
  , countEntries :: !Bool
  , ccState     :: CostCentreState
  , revParents  :: [Id]
  , filters     :: [CallerCcFilter]
  , inRetainedOperand :: !Bool
  }

addParent :: Id -> Env -> Env
addParent i env = env { revParents = i : revParents env }

parents :: Env -> [Id]
parents env = reverse (revParents env)

needsCallSiteCostCentre :: Env -> Id -> Bool
needsCallSiteCostCentre env i =
    any matches (filters env)
  where
    matches :: CallerCcFilter -> Bool
    matches ccf =
        checkModule && checkFunc
      where
        checkModule =
          case ccfModuleName ccf of
            Just modFilt
              | Just iMod <- nameModule_maybe (varName i)
              -> moduleName iMod == modFilt
              | otherwise -> False
            Nothing -> True
        checkFunc =
            occNameMatches (ccfFuncName ccf) (getOccName i)


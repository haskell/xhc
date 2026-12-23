{-# LANGUAGE MultiWayIf #-}
-- | The Core of a definition in the form that -freuse-definitions stores.
module GHC.HsToCore.Reuse
  ( storedForm, reusedCore
  ) where

import GHC.Prelude

import GHC.Core
import GHC.Core.FVs (exprFreeVarsList, exprSomeFreeVarsList)
import GHC.Core.Lint.SubstTypeLets (substTypeLetsExpr)
import GHC.Core.Seq (seqExpr)
import GHC.Core.Termination (isLogicalProofType)
import GHC.Core.Tidy (tidyExpr)
import GHC.Core.TyCo.FVs (tyCoVarsOfCo, tyCoVarsOfType)
import GHC.Core.Type (isManyTy)
import GHC.CoreToIface (toIfaceExpr)
import GHC.Data.FastString (bytesFS)
import GHC.Driver.Env (hsc_logger)
import GHC.HsToCore.Monad
import GHC.HsToCore.Types (ds_if_env, ds_mod, ds_reuse, ds_type_env)
import GHC.Iface.Recomp.Binary (computeFingerprint, putNameLiterally)
import GHC.Iface.Syntax (IfaceExpr, freeNamesIfExpr)
import GHC.IfaceToCore (tcIfaceExpr)
import GHC.Tc.Reuse.State
import GHC.Tc.Types (IfGblEnv(if_rec_types))
import GHC.Tc.Utils.Monad (getGblEnv, setEnvs, tryAllM, updTopEnv)
import GHC.Types.Id (Id, idDetails, idMult, idName)
import GHC.Types.Id.Info (IdDetails(..))
import GHC.Types.Literal (Literal(LitString))
import GHC.Types.Name (Name, getName, isExternalName, nameIsLocalOrFrom, nameSrcSpan)
import GHC.Types.Name.Env (lookupNameEnv)
import GHC.Types.Name.Set (nameSetElemsStable)
import GHC.Types.TypeEnv (TypeEnv, extendTypeEnvWithIds, lookupTypeEnv)
import GHC.Types.Unique.Set (nonDetEltsUniqSet)
import GHC.Types.Var (TerminationMode(LogicalMode), isNonCoVarId, varTermMode, varType)
import GHC.Types.SrcLoc (SrcSpan(RealSrcSpan), srcSpanFile)
import GHC.Types.Var.Env (emptyTidyEnv)
import GHC.Types.Var.Set (emptyVarSet, unionVarSet, unionVarSets)
import GHC.Driver.Env.KnotVars (KnotVars(..))
import GHC.Utils.Logger (pushLogHook)
import GHC.Utils.Outputable (ppr, showSDocUnsafe, text, (<+>))
import GHC.Utils.Panic (pprPanic)

import Control.Exception (evaluate)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as BS
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Maybe (isNothing)

{- Note [Core in the form that GHC stores]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-freuse-definitions stores the Core of a function as interface syntax. If GHC writes
Core and reads it again, it gets equivalent Core, but not the same Core:

* The tidier makes the names of local variables distinct: x, x1 and so on. These
  names can enter the interface with an unfolding.
* The reader computes the type of a case binder and of a case again, and it looks up
  the global names in the current environment.

* Interface syntax has no `let` for a type. The desugarer writes such a `let` for a
  match on a constructor with type variables, and the body has the right type only
  after the substitution. So 'substTypeLetsExpr' comes first.

So a module with a reused function could get another interface than a new build. To
prevent this, the desugarer gives the stored form also to a function that GHC has just
checked: 'storedForm' writes and reads the Core of each function that GHC can
reuse. Then both builds work with the same Core.

A module with the flag can still differ from the same module without it. The optimiser
can make other helper functions, and GHC can find the table of more functions. The
known case is an as-pattern on a constructor that has a field with a `forall` type:

    f h@(MkAlg r t) = g h (r @x)

The equations of the extra table are right. 'simpleOptExpr' replaces h by the case
binder. The desugarer gives each such binder the unique 'wildCardKey', and
'descendCase' in GHC.Tc.Gen.SourceClosure takes a binder with this unique as unused. So
it does not know the value of h, and f gets no table. The reader of the stored form
makes a new unique, so there f gets one. TODO: correct this in 'descendCase'. Then both
forms give the same tables.

The readers of Core ask at different times: for an early table, for the final tables,
and for the program. The reader of the interface syntax takes a global name from the
environment at that time, so a call has the table that the function has then. The
program also sees the evidence of the module ('nospec'). If the forms of one function
differ, then GHC must store more than one ('rs_core_forms' counts them).

GHC does not store a function whose Core mentions evidence at the top level, or has a
linear case or let: interface syntax drops the multiplicity. Such a function keeps its
Core, and so does each function that GHC cannot store for another reason.

Keep the original Core for a logical proof parameter too. Interface syntax drops
the source location of a local binder. Without it, the desugarer cannot warn
about an unused proof. See Note [Unused logical proofs] in GHC.HsToCore.
The interface also has no mode for a case or let binder.

In an early round, the type environment is not complete. An instance, a table or a
synthesized family that the Core mentions can be absent. An occurrence of a function can
also have a table while the function in the environment has none: the type checker makes
the table `U:f` when a type first needs it, and puts it into the environment at the end of
a round. The reader would take f without the table. Then `f x` is not an index any more,
and Core that uses it in a type is ill-typed ('lostTables'). GHC does not store these
functions, and neither one with a type that mentions a value of the module without a
table ('valuesInTypes').
-}

-- | The Core of a function after GHC wrote and read it. 'Nothing' without
-- -freuse-definitions, or if GHC cannot store it.
-- See Note [Core in the form that GHC stores].
storedForm :: Id -> CoreExpr -> DsM (Maybe CoreExpr)
storedForm bndr raw_rhs = do
    env <- getGblEnv
    case ds_reuse env of
      Nothing -> pure Nothing
      Just st -> do
        -- All other functions keep their Core.
        wanted <- liftIO (isStorableCheck st (ds_mod env) name)
        if not wanted then pure Nothing else do
          let rhs  = substTypeLetsExpr raw_rhs
              expr = toIfaceExpr (tidyExpr emptyTidyEnv rhs)
              no why = liftIO (addCoreForm st name (Left why)) >> pure Nothing
          if | any (not . isExternalName . getName) (exprFreeVarsList rhs)
               -> no "its Core mentions evidence at the top level"
             | hasLinearBinder rhs -> no "its Core has a linear case or let"
             | hasLogicalBinder rhs -> no "its Core needs the location or mode of a logical binder"
             | v : _ <- valuesInTypes rhs
               -> no ("a type in its Core mentions a value without a table: " ++ showSDocUnsafe (ppr v))
             | otherwise -> do
              type_env <- storedTypeEnv st
              let absent = [ n | n <- nameSetElemsStable (freeNamesIfExpr expr), nameIsLocalOrFrom (ds_mod env) n
                               , isNothing (lookupTypeEnv type_env n) ]
              case absent of { n : _ -> no ("an early round needs its Core and does not have " ++ showSDocUnsafe (ppr n)); [] -> do
              result <- readStored st expr
              case result of
                Left why   -> no ("ERROR: GHC cannot read its Core again: " ++ why)
                Right core
                  | lost : _ <- lostTables rhs core
                  -> no ("the environment has no table yet for " ++ showSDocUnsafe (ppr lost))
                  | otherwise -> do
                  liftIO (addCoreForm st name
                            (Right (CoreForm (computeFingerprint putNameLiterally expr) expr (mentionsSource name rhs))))
                  pure (Just core) }
  where
    name = idName bndr

-- | The values of the module that a type in the expression mentions as a variable.
-- Interface syntax has only local variables there.
valuesInTypes :: CoreExpr -> [Name]
valuesInTypes expr = [ idName v | v <- nonDetEltsUniqSet (go expr), isId v, isExternalName (idName v) ]
  where
    type_vars = tyCoVarsOfType
    bndr_vars b = type_vars (varType b)
    go e = case e of
      Type ty               -> type_vars ty
      Coercion co           -> tyCoVarsOfCo co
      App f a               -> go f `unionVarSet` go a
      Lam b body            -> bndr_vars b `unionVarSet` go body
      Let (NonRec b r) body -> bndr_vars b `unionVarSet` go r `unionVarSet` go body
      Let (Rec prs) body    -> unionVarSets (go body : [ bndr_vars b `unionVarSet` go r | (b, r) <- prs ])
      Case s b ty alts      -> unionVarSets (go s : bndr_vars b : type_vars ty :
                                             [ unionVarSets (go r : map bndr_vars bs) | Alt _ bs r <- alts ])
      Cast body co          -> go body `unionVarSet` tyCoVarsOfCo co
      Tick _ body           -> go body
      Pack schema w body    -> type_vars schema `unionVarSet` type_vars w `unionVarSet` go body
      Unpack w b scrut body -> bndr_vars w `unionVarSet` bndr_vars b `unionVarSet` go scrut `unionVarSet` go body
      Var{}                 -> emptyVarSet
      Lit{}                 -> emptyVarSet

-- | The functions that have a table in the first expression and none in the second one.
-- See Note [Core in the form that GHC stores].
lostTables :: CoreExpr -> CoreExpr -> [Name]
lostTables before after = [ idName v | v <- ids before, hasTable v, idName v `notElem` with_table ]
  where
    ids        = exprSomeFreeVarsList isId
    with_table = [ idName v | v <- ids after, hasTable v ]
    hasTable v = case idDetails v of
      SourceTableId{}               -> True
      UninterpTableId{}             -> True
      CheckedClosureSourceTableId{} -> True
      _                             -> False

-- | Interface syntax has no multiplicity for the binder of a case or a let.
hasLinearBinder :: CoreExpr -> Bool
hasLinearBinder = anyExpr $ \case
    Case _ bndr _ _     -> linear bndr
    Let (NonRec bndr _) _ -> linear bndr
    Let (Rec prs) _     -> any (linear . fst) prs
    _                   -> False
  where
    linear bndr = isId bndr && not (isManyTy (idMult bndr))

-- | Does the check need more information about a logical binder than the
-- interface stores? See Note [Core in the form that GHC stores].
hasLogicalBinder :: CoreExpr -> Bool
hasLogicalBinder = anyExpr $ \case
    Lam bndr _            -> isNonCoVarId bndr && logical bndr && isLogicalProofType (varType bndr)
    Case _ bndr _ _       -> logical bndr
    Let (NonRec bndr _) _ -> logical bndr
    Let (Rec prs) _       -> any (logical . fst) prs
    _                     -> False
  where
    logical bndr = varTermMode bndr == LogicalMode

-- | Does the Core contain a position of the source? The desugarer writes a position as
-- a string with the name of the source file, in the message of a failed match and in
-- a call stack. A string of the user with this name also counts, which is harmless.
mentionsSource :: Name -> CoreExpr -> Bool
mentionsSource name = anyExpr $ \case
    Lit (LitString text) -> file `BS.isInfixOf` text
    _                    -> False
  where
    file = case nameSrcSpan name of
      RealSrcSpan at _ -> bytesFS (srcSpanFile at)
      _                -> BS.empty   -- it is in each string

-- | Is there a part of the expression with this property?
anyExpr :: (CoreExpr -> Bool) -> CoreExpr -> Bool
anyExpr has = go
  where
    go expr = has expr || case expr of
      Lit{}                 -> False
      Var{}                 -> False
      Type{}                -> False
      Coercion{}            -> False
      App f a               -> go f || go a
      Lam _ body            -> go body
      Let (NonRec _ r) body -> go r || go body
      Let (Rec prs) body    -> any (go . snd) prs || go body
      Case s _ _ alts       -> go s || or [ go r | Alt _ _ r <- alts ]
      Cast body _           -> go body
      Tick _ body           -> go body
      Pack _ _ payload      -> go payload
      Unpack _ _ s body     -> go s || go body

-- | The Core of a function that GHC did not check again.
-- See Note [Stand-in for a reused definition] in GHC.Hs.Expr.
reusedCore :: Name -> DsM CoreExpr
reusedCore name = do
    reuse  <- ds_reuse <$> getGblEnv
    stored <- liftIO (maybe (pure Nothing) (fmap (`lookupNameEnv` name) . reusedDefinitions) reuse)
    core <- case (reuse, stored) of
      (Just st, Just def) -> readStored st (st_core def)
      _                   -> pure (Left "GHC has no stored Core")
    case core of
      Right rhs -> pure rhs
      Left why  -> pprPanic "reusedCore" (ppr name <+> text why)

-- | Read stored Core in the current environment, or say why that fails.
readStored :: ReuseState -> IfaceExpr -> DsM (Either String CoreExpr)
readStored st expr = do
    env      <- getGblEnv
    type_env <- storedTypeEnv st
    printed  <- liftIO (newIORef "")
    let (if_gbl, if_lcl) = ds_if_env env
        this_mod  = ds_mod env
        if_gbl'   = if_gbl { if_rec_types = KnotVars [this_mod] $ \mod ->
                               if mod == this_mod then Just (pure type_env) else Nothing }
        -- The reader prints why it fails. Keep the text for -ddump-reused-definitions.
        keep _ _ _ message = writeIORef printed (showSDocUnsafe message)
        quiet = updTopEnv (\hsc -> hsc { hsc_logger = pushLogHook (const keep) (hsc_logger hsc) })
    -- Force the result, so that an error in it does not stop the compiler later.
    result <- quiet $ tryAllM $ setEnvs (if_gbl', if_lcl) $ do
      core <- tcIfaceExpr expr
      _ <- liftIO (evaluate (seqExpr core))
      pure core
    reason <- liftIO (readIORef printed)
    pure $ case result of
      Right core -> Right core
      Left err   -> Left (unwords (words (if null reason then show err else reason)))

-- | The environment for the reader. In an early round, the type environment does not
-- have all functions yet, so add the ones that GHC has checked or reused.
storedTypeEnv :: ReuseState -> DsM TypeEnv
storedTypeEnv st = do
    type_env <- ds_type_env <$> getGblEnv
    checked  <- liftIO (topIds st)
    pure (extendTypeEnvWithIds type_env [ v | v <- checked, isNothing (lookupTypeEnv type_env (idName v)) ])

{-# LANGUAGE TypeFamilies #-}

module GHC.Rename.Codata (expandCodata, recordCodataLayouts) where

import GHC.Prelude

import GHC.Builtin.WiredIn.Types (eqTyCon_RDR)
import GHC.Core.DataCon (dataConName)
import GHC.Core.Type (dropForAlls, splitFunTy_maybe, splitTyConApp_maybe)
import GHC.Core.TyCon (tyConDataCons, tyConName, tyConNamedCodataObservations)
import GHC.Data.Bag (filterBag)
import GHC.Data.FastString (fsLit)
import GHC.Hs
import qualified GHC.LanguageExtensions as LangExt
import GHC.Rename.Env (DeprecationWarnings(AllDeprecationWarnings), addUsedGRE, lookupTermOccRn)
import {-# SOURCE #-} GHC.Rename.Splice (checkThLocalNameNoLift)
import GHC.Tc.Errors.Types (TcRnMessage(..))
import GHC.Tc.Types.TH (thLevelIndex, thLevelIndexFromImportLevel)
import GHC.Tc.Utils.Env (isBrackLevel, tcLookupGlobal)
import GHC.Tc.Utils.Monad
  ( RnM, TcGblEnv(..), CoinductiveOrigin(..), failAt, getGlobalRdrEnv, getThLevel
  , newNameAt, setSrcSpanA, updTcRef, xoptM )
import GHC.Types.Basic (DoPmc(DoPmc), GenReason(CodataProducer), Origin(FromSource, Generated))
import GHC.Types.Id (idType)
import GHC.Types.Name (nameModule_maybe, nameOccName)
import GHC.Types.Name.Env (alterNameEnv)
import GHC.Types.Name.Occurrence (OccName, dataName, isTvOcc, mkOccName, occNameString, tvName, varName)
import GHC.Types.Name.Reader
  ( GlobalRdrElt, GlobalRdrEltX(gre_imp), ImpDeclSpec(is_isboot)
  , ImportSpec(is_decl), RdrName, WithUserRdr(..), greName, greQualModName, importSpecLevel
  , isImportedGRE, isUnqual
  , lookupGRE_Name, mkRdrQual, mkRdrUnqual, mkUnqual, nameRdrName
  , rdrNameExactName_maybe, rdrNameOcc )
import GHC.Types.SourceText (SourceText(..))
import GHC.Types.SrcLoc
import GHC.Types.TyThing (TyThing(AnId))
import GHC.Types.Var (Specificity(SpecifiedSpec))
import GHC.Unit.Module (IsBootInterface(NotBoot))
import GHC.Utils.Lexeme (okConOcc)
import GHC.Utils.Outputable

import Control.Monad (unless, when)
import Data.Data (Data, cast, gmapQ)
import Data.Either (partitionEithers)
import Data.Foldable (toList)
import Data.List (nub, partition, unzip4)
import Data.List.NonEmpty (NonEmpty((:|)))
import Data.Maybe (catMaybes, isJust, isNothing, mapMaybe)

{- Note [Lowering codata observations]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A data declaration with observation signatures uses one lifted constructor.
Each constructor field holds one observation. An explicit constructor must
declare exactly these fields and the uniform result type. Otherwise the
generated constructor name cannot occur in source as a constructor identifier.
An observation matches this constructor and returns its field. The match
demands the receiver. The other fields remain lazy, including with StrictData.

A complete set of copattern equations constructs this value. Each observation
body is delayed in its own field and binds its own producer arguments.
The producer accepts its arguments lazily. For ordinary value arguments,
tcFunBindMatches replaces the generated lazy patterns with variables
because a LazyPat requires a lifted argument. Keep the unrestricted
multiplicity check and use CodataProducer to suppress implicit Strict
bangs on the forwarding match. Keep the original lazy patterns for
other binders and for Logical. Each field still applies the written
patterns under the module's normal Strict settings.
This gives the source forms an ordinary Haskell meaning for seq and bottom.
It introduces no eta rule for codata and asserts no productivity verdict.
Use the coinductive datatype mark when checking positivity, sized corecursion
and logical finiteness. See Note [Coinductive datatypes and future SizedTypes]
in GHC.Tc.Gen.Totality.

The surface form follows coinductive records in Agda. For index-specific
observations and copatterns see Ostermann and Jabs, ESOP 2018,
"Dualizing Generalized Algebraic Data Types by Matrix Transposition".
-}

-- | Expand observations and copattern equations in one declaration group.
expandCodata :: HsGroup GhcPs
             -> RnM (HsGroup GhcPs, [(RdrName, [OccName])], [(RdrName, SrcSpan)])
expandCodata group@HsGroup { hs_valds = ValBinds val_ann val_decls } = do
  enabled <- xoptM LangExt.GAcoDTs
  if not enabled then pure (group, [], []) else do
    strict_data <- xoptM LangExt.StrictData
    (tycl_groups, codata_decls) <- fmap unzip $ mapM (expandGroup strict_data) (hs_tyclds group)
    let (observations_by_type, generated_binds, generated_docs, layouts) = unzip4 (concat codata_decls)
        observations = concat observations_by_type
    grouped <- groupNullaryCopatterns observations val_decls
    let local_values =
          [name | VbBind (L _ bind) <- grouped, name <- collectHsBindBinders CollNoDictBinders bind]
        obs_results = [(observationName obs, observationResultSpan obs) | obs <- observations]
    val_decls' <- mapM (expandProducer observations local_values) grouped
    pure (group { hs_tyclds = tycl_groups
                , hs_valds = ValBinds val_ann (concat generated_binds ++ val_decls')
                , hs_docs = concat generated_docs ++ hs_docs group },
          catMaybes layouts, obs_results)
  where
    expandGroup strict_data tycl_group = do
      (decls, infos) <- fmap unzip $ mapM (expandDecl strict_data) (group_tyclds tycl_group)
      pure (tycl_group { group_tyclds = decls }, concat infos)
expandCodata group = pure (group, [], [])

-- | Give the already allocated datatype names their parsed observation order.
recordCodataLayouts :: TcGblEnv -> HsGroup GhcRn -> [(RdrName, [OccName])] -> RnM ()
recordCodataLayouts _ _ [] = pure ()
recordCodataLayouts env group layouts =
  updTcRef (tcg_coinductive env) $ \known -> foldl' attach known
    [ (owner, fields)
    | decl <- tyClGroupTyClDecls (hs_tyclds group)
    , let owner = tcdName (unLoc decl)
    , Just fields <- [lookup (mkRdrUnqual (nameOccName owner)) layouts] ]
  where
    attach known (owner, fields) = alterNameEnv (fmap set_layout) known owner
      where
        set_layout (name, loc, CodataDeclaration{}) = (name, loc, CodataDeclaration fields)
        set_layout info = info

-- | An observer identifies the storage constructor and all observers of its type.
data Observation = Observation
  { observationName :: RdrName
  , observationOwner :: RdrName
  , observationStorage :: RdrName
  , observationMembers :: [RdrName]
  , observationResultSpan :: SrcSpan
  }

{- Note [Documentation for codata observations]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The parser stores an observation's declaration documentation in con_doc.
After lowering, the observation has a value signature. Add a DocCommentNext
with the signature's span. topDecls in GHC.HsToCore.Docs sorts documentation
before signatures at an equal span. Keep the span inside the documentation
for resolving links and reporting diagnostics.
-}

-- | Replace observer declarations by a lazy product and projections.
expandDecl :: Bool -> LTyClDecl GhcPs
           -> RnM (LTyClDecl GhcPs, [([Observation], [ValBind GhcPs GhcPs],
                                      [LDocDecl GhcPs], Maybe (RdrName, [OccName]))])
expandDecl strict_data (L loc decl@DataDecl
  { tcdLName = owner, tcdTyVars = params
  , tcdDataDefn = defn@HsDataDefn { dd_cons = DataTypeCons False constructors } })
  | documented@(_:_) <- mapMaybe observation constructors
  , let observations = map fst documented = do
      in_quote <- isBrackLevel <$> getThLevel
      when in_quote $
        invalidCodata (locA loc) $
          text "GAcoDTs declarations are not supported in Template Haskell declaration quotations."
      mapM_ (\(_, sig) -> do
        rejectObservationWhere sig
        rejectObservationSplices sig) observations
      let owner_name = unLoc owner
          names = map (unLoc . fst) observations
          generated = mkUnqual dataName (fsLit ("$GAcoDT:" ++ occNameString (rdrNameOcc owner_name)))
          strictness = if strict_data then SrcLazy else NoSrcStrict
      unless (length names == length (nub names)) $
        invalidCodata (locA loc) (text "Codata observations must have distinct names.")
      parameters <- case traverse hsLTyVarName (hsQTvExplicit params) of
        Just parameters -> pure parameters
        Nothing -> invalidCodata (locA loc) (text "Codata requires named datatype parameters.")
      (fields, result_spans) <- unzip <$> mapM (observationField owner_name parameters) observations
      (storage, doc, storage_fields, layout) <-
        case [con | con <- constructors, isNothing (codataObservationSig (unLoc con))] of
          [] -> pure (L (getLoc owner) generated, Nothing, map hsPlainTypeField fields, Nothing)
          [con] -> do
            (storage, doc, storage_fields) <- checkNamedStorage owner parameters fields con
            pure (storage, doc, storage_fields, Just (owner_name, map rdrNameOcc names))
          _ -> invalidCodata (locA loc) $
            text "A codata declaration can have only one explicitly named constructor."
      let storage_con = L (noAnnSrcSpan (locA loc)) ConDeclH98
            { con_ext = noExtField, con_name = storage
            , con_modifiers = [], con_telescope = [], con_doc = doc
            , con_args = PrefixCon noExtField
                [ field { cdf_bang = strictness } | field <- storage_fields ] }
          decl' = L loc decl { tcdDataDefn = defn { dd_cons = DataTypeCons False [storage_con] } }
          mark = VbSig (L loc (CoinductiveSig (noAnn, NoSourceText) owner))
          projections = concat (zipWith (mkObservation (unLoc storage) (length names)) [0..] observations)
      let infos = [Observation name owner_name (unLoc storage) names sp
                  | (name, sp) <- zip names result_spans]
          observation_docs =
            [ L (noAnnSrcSpan (getLocA name)) (DocCommentNext comment)
            | ((name, _), Just comment) <- documented ]
      pure (decl', [(infos, mark : projections, observation_docs, layout)])
  where
    observation (L _ con@ConDeclGADT { con_names = names, con_doc })
      | [name] <- toList names, Just sig <- codataObservationSig con =
          Just ((name, sig), con_doc)
    observation _ = Nothing
expandDecl _ decl = pure (decl, [])

-- | Report block-local types at their declaration. See whereConDecl in
-- GHC.Parser.PostProcess for the wrapper it gives to an observation.
rejectObservationWhere :: LHsSigType GhcPs -> RnM ()
rejectObservationWhere (L _ HsSig { sig_body = L _ (XHsType
    (HsTypeLet (let_kw, _) _ _ (binding :| _) _)) })
  | not (isGoodSrcSpan (getEpTokenSrcSpan let_kw)) =
      invalidCodata (getLocA binding) $
        text "Type declarations inside a codata observation block are not supported." $$
        text "Use a top-level type synonym."
rejectObservationWhere _ = pure ()

-- | Reject a written type splice before its signature is copied into storage.
-- Renaming both copies would run the splice twice.
rejectObservationSplices :: Data a => a -> RnM ()
rejectObservationSplices node
  | Just (L loc HsSpliceTy{}) <- (cast node :: Maybe (LHsType GhcPs)) =
      invalidCodata (locA loc) $
        text "Type splices and quasiquotes in codata observation signatures are not supported." $$
        text "Use a top-level type synonym."
  | otherwise = sequence_ (gmapQ rejectObservationSplices node)

-- | Validate an explicitly named codata constructor against its observations.
checkNamedStorage :: LocatedN RdrName -> [RdrName] -> [LHsType GhcPs] -> LConDecl GhcPs
                  -> RnM (LocatedN RdrName, Maybe (LHsDoc GhcPs), [HsConDeclField GhcPs])
checkNamedStorage owner params fields (L loc decl)
  | ConDeclGADT { con_names = names, con_modifiers = []
                , con_outer_bndrs = L _ HsOuterImplicit{}, con_telescope = []
                , con_g_args = PrefixConGADT _ args, con_res_ty = result
                , con_doc = doc } <- decl
  , [name] <- toList names = do
      unless (samePlainType (mkHsAppTys (tyVar (unLoc owner)) (map tyVar params)) result) $
        invalidCodata (getLocA result) $
          text "A named codata constructor must return the codata type with its declared parameters in order."
      unless (length args == length fields && and (zipWith sameField args fields)) $
        invalidCodata (locA loc) $
          text "A named codata constructor must have one plain field for each observation, with matching types in observation order."
      pure (name, doc, args)
  | otherwise = invalidCodata (locA loc) $
      text "A named codata constructor requires a single prefix name and implicit quantification."
  where
    sameField CDF{ cdf_type = slot, cdf_unpack = NoSrcUnpack, cdf_bang = NoSrcStrict
                 , cdf_multiplicity = HsModifiedFunArr _ [] (HsStandardArr _) } obs =
      samePlainType slot obs
    sameField _ _ = False
    tyVar name = noLocA (HsTyVar noAnn NotPromoted (noLocA name))

-- | Compare the permitted uniform constructor types before renaming.
-- Ignore parentheses. Require both types to have the same source names.
samePlainType :: LHsType GhcPs -> LHsType GhcPs -> Bool
samePlainType lhs rhs = case (unLoc lhs, unLoc rhs) of
  (HsParTy _ ty, _) -> samePlainType ty rhs
  (_, HsParTy _ ty) -> samePlainType lhs ty
  (HsTyVar _ promoted1 name1, HsTyVar _ promoted2 name2) ->
    promoted1 == promoted2 && unLoc name1 == unLoc name2
  (HsAppTy _ fun1 arg1, HsAppTy _ fun2 arg2) ->
    samePlainType fun1 fun2 && samePlainType arg1 arg2
  (HsFunTy _ (HsModifiedFunArr _ [] (HsStandardArr _)) arg1 res1,
   HsFunTy _ (HsModifiedFunArr _ [] (HsStandardArr _)) arg2 res2) ->
    samePlainType arg1 arg2 && samePlainType res1 res2
  (HsListTy _ ty1, HsListTy _ ty2) -> samePlainType ty1 ty2
  (HsTupleTy _ HsBoxedOrConstraintTuple tys1, HsTupleTy _ HsBoxedOrConstraintTuple tys2) ->
    length tys1 == length tys2 && and (zipWith samePlainType tys1 tys2)
  _ -> False

{- Note [Index refinements in codata observations]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A refined receiver C ('Succ n) a gives the hidden field the type
forall n. i ~ 'Succ n => result, where i is the datatype parameter.
The observer supplies the equality by matching the constructor at its
declared receiver type. All other receiver arguments must be the corresponding
datatype parameters. A variable in one of those arguments is already in scope
and does not need a new forall if it also occurs beneath the promoted constructor.

A witness can use the same spelling as i. In that case bind a fresh carrier
before it can shadow i. The field type has the following form if the witness
is also named i.

  forall carrier. carrier ~ i => forall i. carrier ~ 'Succ i => result

The first equality refers to the datatype parameter. The second refers to
the witness. Keep the written result under its original quantifiers. Thus a
quantifier inside the result can still shadow a witness without changing
either equality.
-}

-- | Construct storage for a uniform or a singly refined observation.
observationField :: RdrName -> [RdrName] -> (LocatedN RdrName, LHsSigType GhcPs)
                 -> RnM (LHsType GhcPs, SrcSpan)
observationField owner params (name, sig)
  | HsSig { sig_bndrs = HsOuterImplicit {}, sig_body = body } <- unLoc sig
  , HsFunTy _ (HsModifiedFunArr _ [] (HsStandardArr _)) receiver result <- unLoc (stripParens body)
  , (HsTyVar _ NotPromoted receiver_name, args) <- typeApplication receiver []
  , owner == unLoc receiver_name, length params == length args =
      case [(parameter, arg) | (parameter, arg) <- zip params args
                             , typeVariable arg /= Just parameter] of
        [] -> pure (result, getLocA result)
        [(index, arg)]
          | (HsTyVar _ IsPromoted _, index_args) <- typeApplication arg []
          , Just variables <- traverse typeVariable index_args
          , length variables == length (nub variables) -> do
              gadts <- xoptM LangExt.GADTs
              families <- xoptM LangExt.TypeFamilies
              unless (gadts || families) $
                invalidCodata (getLocA sig) $
                  text "A refined observation requires GADTs or TypeFamilies."
              let uniform = filter (/= index) params
              field <- refinedField index arg (filter (`notElem` uniform) variables) result
              pure (field, getLocA result)
        _ -> invalidReceiver
  | otherwise = invalidReceiver
  where
    invalidReceiver = invalidCodata (getLocA sig) $
      text "Observation" <+> quotes (ppr name) <+>
      text "must take the fully applied codata type as its first argument." $$
      text "Use the declared parameters in order. One parameter may be refined by a promoted constructor applied to distinct type variables."

    typeApplication ty args = case unLoc (stripParens ty) of
      HsAppTy _ fun arg -> typeApplication fun (arg : args)
      ty_head -> (ty_head, args)
    typeVariable ty = case unLoc (stripParens ty) of
      HsTyVar _ NotPromoted (L _ tv)
        | isUnqual tv, isTvOcc (rdrNameOcc tv) -> Just tv
      _ -> Nothing
    stripParens (L _ (HsParTy _ body)) = stripParens body
    stripParens ty = ty

-- | Add the equality premise to a stored observation. When the witness
-- shadows the index, first bind a fresh carrier for the index.
refinedField :: RdrName -> LHsType GhcPs -> [RdrName] -> LHsType GhcPs -> RnM (LHsType GhcPs)
refinedField index target witnesses result = do
  -- Exact binders keep their source spelling in scope without reporting
  -- name shadowing for a binder that the compiler introduces.
  binders <- mapM (newBinder . rdrNameOcc) witnesses
  if index `elem` witnesses
    then do
      carrier <- newBinder (mkOccName tvName "$codataIndex")
      pure (quantify [carrier] (qualified carrier (tyVar index) (slot binders carrier)))
    else pure (slot binders index)
  where
    newBinder occ = nameRdrName <$> newNameAt occ (getLocA target)
    slot binders carrier = quantify binders (qualified carrier target result)
    tyVar tv = L (getLoc target) (HsTyVar noAnn NotPromoted (noLocA tv))
    qualified tv rhs body = L (getLoc body) $ HsQualTy noExtField
      (L (getLoc target) (HsContext noAnn [mkHsAppTys (tyVar eqTyCon_RDR) [tyVar tv, rhs]])) body
    quantify [] body = body
    quantify tvs body = L (getLoc body) $ HsForAllTy noExtField
      (mkHsForAllInvisTele noAnn (map binder tvs)) body
    binder tv = L (getLoc target) HsTvb
      { tvb_ext = noAnn, tvb_flag = SpecifiedSpec
      , tvb_var = HsBndrVar noExtField (noLocA tv), tvb_kind = HsBndrNoKind noExtField }

-- | Make a signature and a selector for one field of the private constructor.
mkObservation :: RdrName -> Int -> Int -> (LocatedN RdrName, LHsSigType GhcPs)
              -> [ValBind GhcPs GhcPs]
mkObservation storage count selected (obs, sig) =
  [ VbSig (L loc (TypeSig (noAnn, []) [] [obs] (mkHsWildCardBndrs sig)))
  , VbBind (mkSimpleGeneratedFunBind (locA loc) (unLoc obs) (L loc [receiver]) (var result)) ]
  where
    loc = noAnnSrcSpan (locA (getLoc obs))
    result = mkUnqual varName (fsLit "$observation")
    receiver = L loc ConPat
      { pat_con_ext = noExtField, pat_con = noLocA storage
      , pat_args = PrefixCon noExtField
          [ if i == selected then varPat result else noLocA (WildPat noExtField)
          | i <- [0 .. count - 1] ] }

{- Note [Nullary copatterns]
~~~~~~~~~~~~~~~~~~~~~~~~~~~
The parser keeps @hd ones = rhs@ as an ordinary function equation. The
declaration group identifies it as a copattern only when @hd@ is a local
observation and @ones@ has a unique local signature whose result names that
codata type. A variable pattern in an ordinary function is unaffected.
Parenthesized variable patterns also keep their ordinary interpretation.

Collect the nullary equations from all observations before checking producer
coverage. Ordinary equations are grouped in the parser by their leftmost
name, which is the observation here. The resulting producer uses the same
coverage check as a producer that takes arguments.
-}

-- | Group unambiguous nullary copatterns under their producer.
groupNullaryCopatterns :: [Observation] -> [ValBind GhcPs GhcPs] -> RnM [ValBind GhcPs GhcPs]
groupNullaryCopatterns [] decls = pure decls
groupNullaryCopatterns observations decls = do
  let (clauses, others) = unzip (map splitBinding decls)
      ordinary = concat others
      occupied = concat [collectHsBindBinders CollNoDictBinders bind | VbBind (L _ bind) <- ordinary]
  nullary <- collectProducers occupied (concat clauses)
  pure (ordinary ++ nullary)
  where
    signed =
      [ (unLoc name, signatureOwner (sig_body (unLoc (hswc_body wildcard))))
      | VbSig (L _ (TypeSig _ _ names wildcard)) <- decls
      , name <- names ]

    signatureOwner :: LHsType GhcPs -> Maybe RdrName
    signatureOwner (L _ node) = case node of
      HsTyVar _ NotPromoted name -> Just (unLoc name)
      HsAppTy _ fun _ -> signatureOwner fun
      HsParTy _ body -> signatureOwner body
      _ -> Nothing

    splitBinding binding@(VbBind (L loc fun@FunBind
      { fun_id = observer, fun_matches = group@MG { mg_alts = L alts_loc matches } }))
      | [owner] <- [observationOwner ob | ob <- observations, observationName ob == unLoc observer] =
          let (copatterns, ordinary) = partitionEithers (map (splitMatch observer owner) matches)
          in case ordinary of
               [] -> (copatterns, [])
               _ | null copatterns -> ([], [binding])
                 | otherwise -> (copatterns,
                     [VbBind (L loc (fun { fun_matches = group { mg_alts = L alts_loc ordinary } }))])
    splitBinding binding = ([], [binding])

    splitMatch observer owner (L loc clause@Match
      { m_ctxt = context@FunRhs
          { mc_fixity = Prefix, mc_strictness = NoSrcStrict
          , mc_an = ann@AnnFunRhs { afr_opens = [], afr_closes = [], afr_copattern = Nothing } }
      , m_pats = L pats_loc [L _ (VarPat _ producer)] })
      | let candidate = unLoc producer
      , isUnqual candidate
      , all ((/= candidate) . observationName) observations
      , [Just owner] == [target | (name, target) <- signed, name == candidate] =
          let context' = context
                { mc_fun = producer, mc_an = ann { afr_copattern = Just (AnnCopattern observer noEpTok noEpTok) } }
          in Left (producer, L loc (clause { m_ctxt = context', m_pats = L pats_loc [] }))
    splitMatch _ _ match = Right match

    collectProducers _ [] = pure []
    collectProducers occupied ((producer, clause):clauses)
      | unLoc producer `elem` occupied =
          invalidCodata (getLocA producer) $
            text "A producer cannot mix nullary copatterns with another definition."
      | otherwise = do
          let (same, rest) = partition ((== unLoc producer) . unLoc . fst) clauses
              binding = VbBind (L (getLoc clause) (mkFunBind FromSource producer (clause : map snd same)))
          (binding :) <$> collectProducers occupied rest

{- Note [Imported copatterns]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An imported observation is an ordinary identifier whose first argument is
the codata type. Resolve the written head through the reader environment.
The type's interface lists the observation occurrences in storage order.
The original module and unit of the identifier must also match the owning
type. Re-exports preserve that identity. Wrappers and lookalike names do not.

A producer requires every observation. An imported producer also requires
the exact named storage constructor in scope. Importing the type and all
observations without the constructor still permits clients to observe values.
Only explicitly named storage has a layout in the interface.

The interface stores occurrences instead of references to the observation
declarations. The latter would make the datatype fingerprint depend on the
observations, whose types depend on the datatype. The ordered layout is part
of the parent declaration fingerprint, which covers constructor uses.
Record the observation imports through normal lookup and record use of the
constructor when it allows construction. Remove the observation heads only
after these checks. The generated constructor occurrence uses the exact Name.
Check the stage of the written observation and the constructor before inserting
that occurrence. Exact names do not go through the ordinary stage check.

Expansion takes place before the new value binders enter the reader
environment. Reject an unqualified imported head when this group binds the
same value name. Qualified heads use the reader environment directly.

A SOURCE import declares only the boot interface. The loader can return the
real interface if another import has already loaded it. Require non-SOURCE
import provenance even then, so that loading order cannot grant construction.

One exact name can have imports at multiple levels. Check the stage and record
the use on the same import candidates. For the written observer, first look
up its actual spelling without recording a use. For the generated constructor,
find only its exact name. Prefer imports at the use level if available. If no
import is at that level, keep the non-SOURCE candidates for the normal stage
check, which handles implicit stage persistence and reports stage errors.
-}

-- | Restrict construction to the imports that can supply an observation layout.
ordinaryCopatternImport :: LocatedN RdrName -> GlobalRdrElt -> RnM GlobalRdrElt
ordinaryCopatternImport loc gre
  | isImportedGRE ordinary = do
      current <- thLevelIndex <$> getThLevel
      let here = ordinary { gre_imp = filterBag (at_level current) (gre_imp ordinary) }
      pure (if isImportedGRE here then here else ordinary)
  | otherwise = invalidCodata (getLocA loc) $
      text "A SOURCE import cannot authorize an imported copattern:" <+> quotes (ppr loc)
  where
    ordinary = gre { gre_imp = filterBag ((== NotBoot) . is_isboot . is_decl) (gre_imp gre) }
    at_level current spec = thLevelIndexFromImportLevel (importSpecLevel spec) == current

-- | Resolve a written copattern head to its declared field and storage.
resolveObservation :: [Observation] -> [RdrName] -> LocatedN RdrName -> RnM Observation
resolveObservation observations local_values written@(L _ rdr) =
  case [ob | ob <- observations, observationName ob == rdr] of
    [ob] -> pure ob
    [] -> setSrcSpanA (getLoc written) $ do
      found <- lookupTermOccRn (const (pure ())) rdr
      case found of
        Just gre | isImportedGRE gre -> do
          ordinary <- ordinaryCopatternImport written gre
          checkThLocalNameNoLift (WithUserRdr rdr ordinary <$ written)
          let name = greName ordinary
          thing <- tcLookupGlobal name
          case thing of
            AnId identifier
              | Just (_, _, _, receiver, _) <- splitFunTy_maybe (dropForAlls (idType identifier))
              , Just (owner, _) <- splitTyConApp_maybe receiver
              , let owner_name = tyConName owner
                    fields = tyConNamedCodataObservations owner
              , nameModule_maybe name == nameModule_maybe owner_name
              , nameOccName name `elem` fields
              , [storage] <- tyConDataCons owner -> do
                  when (isUnqual rdr && rdr `elem` local_values) $
                    invalidCodata (getLocA written) $
                      text "A local binding shadows an imported codata observation:" <+> quotes (ppr written)
                  addUsedGRE AllDeprecationWarnings ordinary
                  pure (Observation (nameRdrName name) (nameRdrName owner_name)
                          (nameRdrName (dataConName storage)) (map mkRdrUnqual fields)
                          (getLocA written))
            _ -> notObservation
        _ -> invalidCodata (getLocA written) $
          text "Not in scope: codata observation" <+> quotes (ppr written)
    _ -> invalidCodata (getLocA written) $
      text "Copattern requires a unique observation:" <+> quotes (ppr written)
  where
    notObservation = invalidCodata (getLocA written) $
      quotes (ppr written) <+> text "is not a codata observation with a named constructor."

-- | Check a producer's observation coverage before making its constructor call.
expandProducer :: [Observation] -> [RdrName] -> ValBind GhcPs GhcPs -> RnM (ValBind GhcPs GhcPs)
expandProducer observations local_values (VbBind (L loc fun@FunBind
  { fun_id = producer, fun_matches = MG { mg_alts = L _ matches } }))
  | any (isJust . observer) matches
  , first_match : rest <- matches = do
      (first_observer, first_equation@(first_pats, _)) <- parseMatch first_match
      first <- resolveObservation observations local_values first_observer
      let storage = observationStorage first
          first_key = rdrNameOcc (observationName first)
      case rdrNameExactName_maybe storage of
        Just name -> setSrcSpanA (getLoc first_observer) $ do
          rdr_env <- getGlobalRdrEnv
          case lookupGRE_Name rdr_env name of
            Just gre | isImportedGRE gre, okConOcc (occNameString (nameOccName name)) -> do
              ordinary <- ordinaryCopatternImport first_observer gre
              let constructor = mkRdrQual (greQualModName ordinary) (nameOccName name)
              checkThLocalNameNoLift (WithUserRdr constructor ordinary <$ first_observer)
              addUsedGRE AllDeprecationWarnings ordinary
            _ -> invalidCodata (getLocA first_observer) $
              text "An imported copattern requires the named constructor"
              <+> quotes (ppr name) <+> text "in scope."
        Nothing -> pure ()
      remaining <- checkClauses (observationOwner first) [first_key] rest
      let alternatives = (first_key, first_equation) : remaining
          arity = length (unLoc first_pats)
          args = [mkUnqual varName (fsLit ("$copattern" ++ show i)) | i <- [1..arity]]
      slots <- mapM (slot alternatives args) (observationMembers first)
      let pats = L loc [noLocA (LazyPat noAnn (varPat arg)) | arg <- args]
          match = mkSimpleMatch (mkPrefixFunRhs producer noAnn) pats (mkHsApps (var storage) slots)
          origin | null args = FromSource
                 | otherwise = Generated CodataProducer DoPmc
          fun' = fun { fun_matches = mkMatchGroup origin noAnn (L loc [match]) }
      pure (VbBind (L loc fun'))
  where
    observer (L _ Match { m_ctxt = FunRhs { mc_an = ann } })
      | Just (AnnCopattern name _ _) <- afr_copattern ann = Just name
    observer _ = Nothing

    checkClauses _ _ [] = pure []
    checkClauses owner seen (match:rest) = do
      (written, equation) <- parseMatch match
      observation <- resolveObservation observations local_values written
      let key = rdrNameOcc (observationName observation)
      unless (observationOwner observation == owner) $
        invalidCodata (getLocA written) $
          text "Copatterns for a producer must use observations of the same codata type."
      when (key `elem` seen) $
        invalidCodata (getLocA written) $
          text "A producer cannot define an observation twice:" <+> quotes (ppr written)
      ((key, equation) :) <$> checkClauses owner (key : seen) rest

    parseMatch match@(L match_loc Match { m_pats = pats, m_grhss = grhss }) =
      case observer match of
        Nothing -> invalidCodata (locA match_loc) $
          text "A producer cannot mix ordinary equations and copattern equations."
        Just name
          | all variablePattern (unLoc pats), Just rhs <- unguardedRhs grhss -> pure (name, (pats, rhs))
          | otherwise -> invalidCodata (locA match_loc) $
              text "A copattern equation requires variables, lazy variables, or wildcards and an unguarded right-hand side."

    variablePattern (L _ VarPat{}) = True
    variablePattern (L _ WildPat{}) = True
    variablePattern (L _ (LazyPat _ (L _ VarPat{}))) = True
    variablePattern _ = False

    slot alternatives args name = case lookup (rdrNameOcc name) alternatives of
      Nothing -> invalidCodata (getLocA producer) $ text "Missing copattern for observation" <+> quotes (ppr name)
      Just (pats, rhs)
        | null (unLoc pats), null args -> pure rhs
        | length (unLoc pats) == length args -> pure (mkHsApps (mkHsLam pats rhs) (map var args))
        | otherwise -> invalidCodata (getLocA pats) $ text "Copattern equations for a producer must have the same arity."
expandProducer _ _ binding = pure binding

-- | Refer to a producer argument or a generated constructor.
var :: RdrName -> LHsExpr GhcPs
var = noLocA . mkHsVar . noLocA

-- | Bind an argument of a generated function.
varPat :: RdrName -> LPat GhcPs
varPat = noLocA . VarPat noExtField . noLocA

-- | Report an invalid codata declaration or equation at its source location.
invalidCodata :: SrcSpan -> SDoc -> RnM a
invalidCodata loc = failAt loc . TcRnInvalidGAcoDT

{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
-- | Hashes of the renamed source of a module.
module GHC.Tc.Reuse.GroupHash
  ( hashSource
  , sourceFunctionOcc
  ) where

import GHC.Prelude

import GHC.Data.FastString (FastString)
import GHC.Data.ShortText (ShortText)
import GHC.Hs
import GHC.Iface.Recomp.Binary (fingerprintWriter, putNameLiterally)
import GHC.Tc.Gen.Sig (isCompleteHsSig)
import GHC.Tc.Reuse.State (DefinitionSource(..), SourceHashes(..))
import GHC.Tc.Types.ErrCtxt (HsCtxt(ExprCtxt))
import GHC.Types.Name
import GHC.Types.Name.Env
import GHC.Types.Name.Set (elemNameSet, mkNameSet)
import GHC.Types.SourceText (SourceText)
import GHC.Types.SrcLoc
import GHC.Types.Unique.DSet (UniqDSet)
import GHC.Types.Unique.FM (UniqFM)
import GHC.Types.Unique.Set (UniqSet)
import GHC.Unit.Module (Module, ModuleName)
import GHC.Utils.Binary (WriteBinHandle, put_)
import GHC.Utils.Fingerprint (Fingerprint, fingerprintFingerprints, fingerprintString)
import GHC.Utils.Outputable (ppr, showSDocUnsafe)

import Control.Applicative ((<|>))
import Control.Exception (ErrorCall(..), catch)
import Control.Monad (when)
import Data.ByteString (ByteString)
import Data.Data
import Data.Function (on)
import Data.IORef
import Data.List (sortBy)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import System.IO.Unsafe (unsafeInterleaveIO)

{- Note [The hash of a definition]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
With -freuse-definitions, GHC hashes the renamed binding of a function with its
signature and pragmas. If the hash is equal to the one of the last compilation, the
source says the same. 'hashSource' gives these hashes for the conditions 2 and 3 of
Note [When GHC can reuse a definition] in GHC.Tc.Reuse.State. A hash is a walk over
the syntax with "Data.Data":

* A global name is its unit, module and spelling. A local name is its spelling and
  the number of its first occurrence in the definition. The spelling counts, because
  an unfolding in the interface has it. A unique never enters the hash, because it
  is another one in each session.
* Locations, exact-print annotations and source text do not count ('ignored'). The
  renamer makes the sets of names from other parts of the syntax, so these do not
  count either. The same is true for the copies of types that only messages show.
* The renamer arranges operators by their fixity, so the hash covers fixities.
* The renamer keeps a declaration mode in the parsed syntax of the signature.
  Include 'RdrName' in the walk to distinguish %L from %P.
* Record dot syntax can select a function after renaming. For example, the
  renamer expands x.first to a call of getField. The type checker can then
  select the local function first. The expansion does not mention its name.
  Do not hash the definition or its callers. Inspect the original expression
  in 'HsCtxt' before ignoring the context. See Note [Dependent OverloadedRecordDot resolution]
  in GHC.Tc.Gen.App.

The walk must not leave out a part that it does not know. So there is no hash if a
type is not in 'ignored' and has no representation in "Data.Data". Then GHC checks
the definition again. A new type in the syntax can only cost a reuse.

The hash has no positions, so GHC can reuse a function that moved. But the Core of a
function can contain one, for example in the message of a failed match. For such a
function, GHC also compares 'ds_layout', a hash with all positions.
-}

-- | A definition whose result GHC can store: a function with a complete signature
-- and without a SPECIALISE pragma. It can be in a recursive group with others,
-- because the signature cuts the group.
data SourceGroup = SourceGroup
  { sg_name :: Name
  , sg_bind :: LHsBind GhcRn
  , sg_sigs :: [LSig GhcRn]   -- ^ Its signature and pragmas, in source order.
  }

-- | The functions of a renamed group that have a complete signature of their own,
-- in source order.
sourceGroups :: HsGroup GhcRn -> [SourceGroup]
sourceGroups group = case hs_valds group of
    XValBindsLR (HsVBG binds sigs) ->
      let sig_env = foldr add emptyNameEnv sigs
          add sig env = foldr (\n e -> extendNameEnv_C (++) e n [sig]) env (sigOwners sig)
          complete (L _ (TypeSig _ _ [_] ty)) = isCompleteHsSig ty
          complete _                          = False
      in sortBy (leftmost_smallest `on` (nameSrcSpan . sg_name))
         [ SourceGroup name bind owned
         | (_, group_binds) <- binds
         , bind@(L _ FunBind{ fun_id = L _ name }) <- group_binds
         , let owned = fromMaybe [] (lookupNameEnv sig_env name)
         , length (filter isTypeSig owned) == 1, any complete owned
         , not (any isSpecialise owned) ]
    ValBinds{} -> []
  where
    isTypeSig (L _ TypeSig{}) = True
    isTypeSig _               = False
    isSpecialise (L _ SpecSig{})  = True
    isSpecialise (L _ SpecSigE{}) = True
    isSpecialise _                = False

-- | The declarations without some functions.
withoutGroups :: [SourceGroup] -> HsGroup GhcRn -> HsGroup GhcRn
withoutGroups groups group = case hs_valds group of
    XValBindsLR (HsVBG binds sigs) -> group
      { hs_docs  = []
      , hs_valds = XValBindsLR (HsVBG
          [ (rec_flag, rest) | (rec_flag, group_binds) <- binds
                             , let rest = filter (not . is_group) group_binds, not (null rest) ]
          [ sig | sig <- sigs, let owners = sigOwners sig, null owners || any (not . is_name) owners ]) }
    ValBinds{} -> group
  where
    names     = mkNameSet (map sg_name groups)
    is_name   = (`elemNameSet` names)
    is_group (L _ FunBind{ fun_id = L _ name }) = is_name name
    is_group _                                  = False

{- Note [Reuse and inferred siblings]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
With the monomorphism restriction, consider these bindings:

    x = 1
    a :: Int
    a = x
    b :: Int
    b = x

Checking a can fix the type of x before GHC checks b. At that point x
has a closed type. But changing the signature of a to Integer changes
that type without changing x or b. Reusing the Core of b would give an
Int binding an Integer RHS.

Withhold the hash of a function that mentions a value with an inferred
type. 'reached_hash' propagates this restriction to its callers. Include
the selectors of pattern synonyms. For example, with

    pattern Pick {pick} <- (const x -> pick)
    b = pick ()

the selector has the result type of x. The renamer records the name
of the selector separately from the name of the pattern synonym.

Generated code can also use an inferred type without naming the value
in the source. If an inferred top-level type still has free variables
when its group finishes, check the remaining groups normally. Remember
this decision in 'addTopIds' before the next group can fix the type.
Keep the results of earlier independent checks.
-}

-- | Top-level values without a complete signature.
-- See Note [Reuse and inferred siblings].
inferredValues :: HsGroup GhcRn -> Set.Set OccName
inferredValues group = case hs_valds group of
    vals@(XValBindsLR (HsVBG _ sigs)) ->
      let selectors = map (unLoc . foLabel) (hsPatSynSelectors vals)
          values = collectHsValBinders CollNoDictBinders vals ++ selectors
          signed = Set.fromList
            [ nameOccName name | L _ (TypeSig _ _ names ty) <- sigs
                               , isCompleteHsSig ty, L _ name <- names ]
      in Set.fromList (map nameOccName values) `Set.difference` signed
    ValBinds{} -> Set.empty

-- | Hash the renamed declarations of a module, and what is written before them: the
-- header with the exports, and the imports. The set has all names that the module
-- binds at the top level.
-- See Note [When GHC can reuse a definition] in GHC.Tc.Reuse.State.
hashSource :: Module -> Set.Set OccName -> Bool -> Maybe [LIE GhcPs] -> [LImportDecl GhcRn] -> HsGroup GhcRn -> IO SourceHashes
hashSource this_mod bound has_header exports imports group = do
    (rest, rest_mentions) <- hashSyntax False this_mod bound (\part -> part imports >> part (withoutGroups groups group))
    own <- mapM hash_group groups
    layouts <- mapM (unsafeInterleaveIO . layout) groups
    let header = fingerprintString (show has_header ++ maybe "" (showSDocUnsafe . ppr) exports)
        table  = Map.fromList [ (nameOccName (sg_name g), result) | (g, result) <- zip groups own ]
        -- All functions that one of these functions mentions, directly or not.
        reach seen [] = seen
        reach seen (occ : todo)
          | occ `Set.member` seen = reach seen todo
          | Just (_, mentions) <- Map.lookup occ table = reach (Set.insert occ seen) (Set.toList mentions ++ todo)
          | otherwise = reach seen todo
        from_rest = reach Set.empty (Set.toList rest_mentions)
        definition (g, with_positions) = DefinitionSource
            { ds_name = sg_name g
            , ds_hash = fingerprintFingerprints . concat <$> mapM reached_hash (Set.toAscList reached)
            , ds_reaches = reached
            , ds_layout = with_positions }
          where reached = reach from_rest [nameOccName (sg_name g)]
        -- The order of the set does not depend on uniques.
        reached_hash occ = do
            (hash, _) <- Map.lookup occ table
            (\h -> [fingerprintString (occNameString occ), h]) <$> hash
    pure SourceHashes
      { sh_rest = (\h -> fingerprintFingerprints [header, h]) <$> rest
      , sh_definitions = map definition (zip groups layouts) }
  where
    groups = sourceGroups group
    inferred = inferredValues group
    hash_group g = do
      (hash, mentions) <- hash_with False g
      pure (if Set.disjoint inferred mentions then hash else Nothing, mentions)
    layout g   = fst <$> hash_with True g
    hash_with positions g =
      hashSyntax positions this_mod bound (\part -> part (sg_name g) >> part (sg_bind g) >> part (sg_sigs g))

-- | The definitions that a signature or pragma names.
sigOwners :: LSig GhcRn -> [Name]
sigOwners (L _ sig) = case sig of
    TypeSig _ _ names _      -> map unLoc names
    InlineSig _ name _       -> [unLoc name]
    SpecSig _ name _ _       -> [unLoc name]
    SpecSigE name _ _ _      -> [name]
    SCCFunSig _ name _       -> [unLoc name]
    TerminatingSig _ name    -> [unLoc name]
    TotalSig _ name          -> [unLoc name]
    PartialSig _ name        -> [unLoc name]
    CoinductiveSig _ name    -> [unLoc name]
    TrustedSig _ name        -> [unLoc name]
    ProgrammaticSig _ name   -> [unLoc name]
    _                        -> []

-- | Hash some parts of the syntax. Also return the names of the module that the parts
-- mention; a table stands for its function. Return no hash if the walk finds a part
-- that it does not know, or a name of the module that is not in the given set:
-- 'hashSource' could not follow it. The first argument tells if the positions count.
-- See Note [The hash of a definition].
hashSyntax :: Bool -> Module -> Set.Set OccName -> ((forall a. Data a => a -> IO ()) -> IO ())
           -> IO (Maybe Fingerprint, Set.Set OccName)
hashSyntax positions this_mod bound parts = do
    locals   <- newIORef (0, emptyNameEnv)
    known    <- newIORef True
    mentions <- newIORef Set.empty
    -- Some Data instances raise an error. Such a type is one that the walk does not know.
    hash     <- fingerprintWriter putNameLiterally $ \bh ->
      parts (walk (Walk positions this_mod bh locals known mentions))
        `catch` \(ErrorCall _) -> writeIORef known False
    complete <- readIORef known
    mentioned <- readIORef mentions
    pure (if complete && mentioned `Set.isSubsetOf` bound then Just hash else Nothing, mentioned)

-- | The state of a walk.
data Walk = Walk
  { w_positions :: !Bool                       -- ^ Do the positions count?
  , w_module   :: !Module
  , w_handle   :: !WriteBinHandle
  , w_locals   :: !(IORef (Int, NameEnv Int))  -- ^ The numbers of the local names.
  , w_known    :: !(IORef Bool)                -- ^ False after a part that the walk does not know.
  , w_mentions :: !(IORef (Set.Set OccName))   -- ^ The names of the module.
  }

-- | Write a part of the syntax.
walk :: Data a => Walk -> a -> IO ()
walk w x
    | Just name <- cast x      = put_name name
    | Just occ <- cast x       = put_ bh (occ :: OccName)
    | Just fs <- cast x        = put_ bh (fs :: FastString)
    | Just text <- cast x      = put_ bh (text :: ShortText)
    | Just bytes <- cast x     = put_ bh (bytes :: ByteString)
    | Just mod <- cast x       = put_ bh (mod :: Module)
    | Just mod_name <- cast x  = put_ bh (mod_name :: ModuleName)
    | w_positions w, Just at <- cast x = case at of
        RealSrcSpan real _ -> put_position real
        _                  -> put_ bh False
    | w_positions w, Just at <- cast x = put_position at
    | Just ctxt <- cast x = case ctxt of
        ExprCtxt HsGetField{}   -> writeIORef (w_known w) False
        ExprCtxt HsProjection{} -> writeIORef (w_known w) False
        _                       -> pure ()
    | typeRepTyCon (typeOf x) `Set.member` ignored = pure ()
    | not (w_positions w), typeRepTyCon (typeOf x) `Set.member` positional = pure ()
    | otherwise = case dataTypeRep (dataTypeOf x) of
        AlgRep _ -> do put_ bh (constrIndex (toConstr x))
                       sequence_ (gmapQ (walk w) x)
        NoRep    -> writeIORef (w_known w) False
        _        -> put_ bh (showConstr (toConstr x))   -- a number or a character
  where
    bh = w_handle w
    -- Not the offset in the file, because an edit above the definition changes it.
    put_position at = do
      put_ bh True
      put_ bh (srcSpanFile at)
      mapM_ (put_ bh) [srcSpanStartLine at, srcSpanStartCol at, srcSpanEndLine at, srcSpanEndCol at]
    put_name name
      | isExternalName name = do
          when (nameModule name == w_module w) $
            modifyIORef' (w_mentions w) (Set.insert (sourceFunctionOcc (nameOccName name)))
          put_ bh True
          putNameLiterally bh name
      | otherwise = do
          (next, env) <- readIORef (w_locals w)
          let number = fromMaybe next (lookupNameEnv env name)
          when (number == next) $ writeIORef (w_locals w) (next + 1, extendNameEnv env name next)
          put_ bh False; put_ bh number; put_ bh (nameOccName name)

-- | The function of a table `T:f` or `U:f`. Another name stays.
sourceFunctionOcc :: OccName -> OccName
sourceFunctionOcc occ = fromMaybe occ (sourceTableTermOcc occ <|> uninterpretedTermOcc occ)

-- | The types with positions, for a walk without positions.
-- See Note [The hash of a definition].
positional :: Set.Set TyCon
positional = Set.fromList
    [ con (Proxy :: Proxy SrcSpan), con (Proxy :: Proxy RealSrcSpan)
    , con (Proxy :: Proxy EpAnn), con (Proxy :: Proxy EpaLocation')
    , con (Proxy :: Proxy EpToken), con (Proxy :: Proxy EpUniToken), con (Proxy :: Proxy EpLayout)
    , con (Proxy :: Proxy NoEpAnns), con (Proxy :: Proxy DeltaPos), con (Proxy :: Proxy NameAnn)
    , con (Proxy :: Proxy TrailingAnn), con (Proxy :: Proxy AnnList), con (Proxy :: Proxy AnnParen) ]

-- | The types that do not change the meaning of a definition.
-- See Note [The hash of a definition].
ignored :: Set.Set TyCon
ignored = Set.fromList
    [ con (Proxy :: Proxy SourceText)
    , con (Proxy :: Proxy EpAnnComments)
    , con (Proxy :: Proxy UniqSet), con (Proxy :: Proxy UniqDSet), con (Proxy :: Proxy (UniqFM Name))
    , con (Proxy :: Proxy HsAppTypeSource) ]  -- the type argument as the user wrote it

con :: Typeable t => Proxy t -> TyCon
con = typeRepTyCon . typeRep

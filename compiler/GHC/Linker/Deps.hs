-- The transition from Int to Word64 for uniques makes functions slightly larger
-- without this GHC option some optimizations fail to fire.
-- See https://gitlab.haskell.org/ghc/ghc/-/merge_requests/10568#note_505751
{-# OPTIONS_GHC -fspec-constr-threshold=10000 #-}

{-# LANGUAGE CPP #-}
{-# LANGUAGE RecordWildCards #-}

module GHC.Linker.Deps
  ( LinkDepsOpts (..)
  , LinkDeps (..)
  , getLinkDeps
  , getLinkDepsIfAvailable
  )
where

import GHC.Prelude

import GHC.Platform.Ways

import GHC.Runtime.Interpreter

import GHC.Linker.Types

import GHC.Types.SrcLoc
import GHC.Types.Unique.DSet
import GHC.Types.Unique.DFM

import GHC.Utils.Outputable
import GHC.Utils.Panic
import GHC.Utils.Error

import GHC.Unit.Env
import GHC.Unit.Finder
import GHC.Unit.Module
import GHC.Unit.Home.ModInfo

import GHC.Iface.Errors.Types

import GHC.Utils.Misc
import qualified GHC.Unit.Home.Graph as HUG
import GHC.Data.Maybe

import Control.Applicative
import Control.Monad (filterM, foldM, forM_, unless)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (catchE, runExceptT, throwE)

import System.Directory (doesFileExist)

data LinkDepsOpts = LinkDepsOpts
  { ldObjSuffix   :: !String                        -- ^ Suffix of .o files
  , ldForceDyn    :: !Bool                          -- ^ Always use .dyn_o?
  , ldUnitEnv     :: !UnitEnv
  , ldPprOpts     :: !SDocContext                   -- ^ Rendering options for error messages
  , ldUseByteCode :: !Bool                          -- ^ Use bytecode rather than objects
  , ldMsgOpts     :: !(DiagnosticOpts IfaceMessage) -- ^ Options for diagnostics
  , ldWays        :: !Ways                          -- ^ Enabled ways
  , ldFinderCache :: !FinderCache
  , ldFinderOpts  :: !FinderOpts
  , ldFindByteCode :: !(Module -> ModLocation -> IO (Maybe (IO Linkable)))
  , ldGetDependencies :: !([Module] -> IO ([Module], UniqDSet UnitId))
  }

data LinkDeps = LinkDeps
  { ldNeededLinkables :: [Linkable]
  , ldAllLinkables    :: [LinkableUsage]
  , ldUnits           :: [UnitId]
  , ldNeededUnits     :: UniqDSet UnitId
  , ldStaleModules    :: ModuleSet
    -- ^ Loaded modules whose code no longer matches the home unit graph;
    -- we must drop them before loading their replacements.
    -- See Note [Automatically reloading stale linkables] in GHC.Linker.Loader
  }

-- | Find all the packages and linkables that a set of modules depends on
--
-- Return the module and package dependencies for the needed modules.
-- See Note [Object File Dependencies]
--
-- Fails with an IO exception if it can't find enough files
--
getLinkDeps
  :: LinkDepsOpts
  -> Interp
  -> LoaderState
  -> SrcSpan      -- for error messages
  -> [Module]     -- If you need these
  -> IO LinkDeps  -- ... then link these first
getLinkDeps opts interp pls span mods = do
      result <- planLinkDeps False opts interp pls span mods
      LinkDepsPlan loadable loaded units all_units stale <- either (dieWith opts span) pure result
      lnks <- sequence loadable
      let usages = mkLinkablesUsage (map (interpLinkable interp) lnks)
      -- Do not retain 'Linkable' through lazy usage records.
      pure $! seqList usages (LinkDeps
        { ldNeededLinkables = lnks
        , ldAllLinkables = loaded ++ usages
        , ldUnits = units
        , ldNeededUnits = all_units
        , ldStaleModules = stale
        })

-- | Find the required packages if all home artifacts are available.
-- Invalid interfaces and invalid ways still report errors.
-- See Note [Probing interpreter dependencies].
getLinkDepsIfAvailable :: LinkDepsOpts -> Interp -> LoaderState -> SrcSpan
                       -> [Module] -> IO (Maybe [UnitId])
getLinkDepsIfAvailable opts interp pls span mods = do
  result <- planLinkDeps True opts interp pls span mods
  pure $ case result of
    Right (LinkDepsPlan _ _ units _ _) -> Just units
    Left _ -> Nothing

-- | Newly needed linkables may still need bytecode materialization.
data LinkDepsPlan = LinkDepsPlan [IO Linkable] [LinkableUsage] [UnitId] (UniqDSet UnitId) ModuleSet

planLinkDeps :: Bool -> LinkDepsOpts -> Interp -> LoaderState -> SrcSpan
             -> [Module] -> IO (Either SDoc LinkDepsPlan)
planLinkDeps check_artifacts opts interp pls span mods = do
  checkNonStdWay opts interp span
  get_link_deps check_artifacts opts interp pls mods

get_link_deps
  :: Bool
  -> LinkDepsOpts
  -> Interp
  -> LoaderState
  -> [Module]
  -> IO (Either SDoc LinkDepsPlan)
get_link_deps check_artifacts opts interp pls mods = runExceptT $ do

      -- Three step process:

        -- 1. Find the dependent home-pkg-modules/packages from each iface
        -- (omitting modules from the interactive package, which is already linked)
      (mods_s, pkgs_s) <- lift (ldGetDependencies opts relevant_mods)

      let
        -- 2.  Exclude ones already linked
        --      Main reason: avoid findModule calls in get_linkable
        (mods_unlinked, links_linked) = partitionWith (split_mods emptyModuleSet) mods_s
        pkgs_needed = eltsUDFM $ getUniqDSet pkgs_s `minusUDFM` pkgs_loaded pls

        split_mods stale_mods mod
          | mod `elemModuleSet` stale_mods = Left mod
          | otherwise =
            let is_linked = lookupModuleEnv (objs_loaded pls) mod
                            <|> lookupModuleEnv (bcos_loaded pls) mod
            in case is_linked of
                 Just linkable -> Right linkable
                 Nothing -> Left mod

        -- Find linked modules whose hash disagrees with the home unit graph.
        -- See Note [Automatically reloading stale linkables] in GHC.Linker.Loader
      stale_direct <- lift $ foldM add_if_stale [] links_linked
      let stale_objects = filter is_loaded_object stale_direct
        -- Changed objects invalidate the loaded objects that transitively
        -- depend on them.
        -- See Note [Automatically reloading stale linkables] in GHC.Linker.Loader
      object_taint <-
        if null stale_objects
          then pure []
          else lift $ filterM (depends_on_stale stale_objects)
                 [ m | m <- mods_s
                     , is_loaded_object m
                     , m `notElem` stale_direct ]
      let stale = loadedDependentsClosure pls
                    (mkModuleSet (stale_direct ++ object_taint))
          (mods_needed, links_got)
            | isEmptyModuleSet stale = (mods_unlinked, links_linked)
            | otherwise = partitionWith (split_mods stale) mods_s

        -- 3. Find each home artifact. Only getLinkDeps runs the actions.
      loadable <- mapM get_linkable mods_needed
      pure (LinkDepsPlan loadable links_got pkgs_needed pkgs_s stale)
  where
    unit_env = ldUnitEnv opts
    relevant_mods = filterOut isInteractiveModule mods

    -- See Note [Using Byte Code rather than Object Code for Template Haskell].
    home_object hmi
      | ldUseByteCode opts, isJust (homeModInfoByteCode hmi) = Nothing
      | otherwise = homeModInfoObject hmi

    -- See Note [Probing interpreter dependencies].
    add_if_stale acc lu =
      HUG.lookupHugByModule m (ue_home_unit_graph unit_env) >>= \case
        Just hmi
          | Just obj <- home_object hmi -> compare_hash obj
          | Just bc <- homeModInfoByteCode hmi
          -> if check_artifacts then pure (m : acc) else compare_hash bc
        _ -> pure acc
      where
        m = linkableModule lu
        compare_hash l
          | linkableHash l /= linkableHash lu = pure (m : acc)
          | otherwise = pure acc

    is_loaded_object m =
      elemModuleEnv m (objs_loaded pls) && not (elemModuleEnv m (bcos_loaded pls))

    depends_on_stale stale_objects m = do
      (deps, _) <- ldGetDependencies opts [m]
      pure (any (`elem` stale_objects) deps)

    no_obj mod = missing (text "cannot find object file for module" <+> quotes (ppr mod))
    missing reason = throwE (reason $$ text "while linking an interpreted expression")

    get_linkable mod = do
      info <- lift $ HUG.lookupHugByModule mod (ue_home_unit_graph unit_env)
      case info of
        Just hmi
          | Just obj <- home_object hmi ->
              catchE (checked_object obj) $ \err -> home_bytecode hmi (throwE err)
          | otherwise -> home_bytecode hmi (no_obj mod)
        Nothing -> from_disk (no_obj mod) $ \loc -> do
          object <- lift $ findObjectLinkableMaybe mod loc
          maybe (no_obj mod) checked_object object
      where
        home_bytecode hmi on_missing
          | Just bc <- homeModInfoByteCode hmi = pure (pure bc)
          | otherwise = from_disk on_missing (const on_missing)

        from_disk on_missing no_bytecode
          | Just home_unit <- ue_homeUnit unit_env = do
              found <- lift $ runFinderM $ findHomeModule
                         (ldFinderCache opts) (ldFinderOpts opts) home_unit (moduleName mod)
              case found of
                Found loc _ -> do
                  bytecode <- lift $ ldFindByteCode opts mod loc
                  maybe (no_bytecode loc) pure bytecode
                _ -> on_missing
          | otherwise = on_missing

    checked_object lnk = do
      forM_ (linkableParts (interpLinkable interp lnk)) $ \case
        DotO file ModuleObject | isJust (interpObjSuffix interp) -> requireFile file
        DotO file _ | check_artifacts -> requireFile file
        _ -> pure ()
      pure (pure lnk)

    requireFile file = do
      exists <- lift (doesFileExist file)
      unless exists (missing (text "cannot find object file" <+> quotes (text file)))

{- Note [Probing interpreter dependencies]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A closed type call can check for executable dependencies before loading
code. Keep bytecode discovery separate from materialization. In particular,
reading linkableHash on home bytecode can compile interface Core and write
foreign stubs. The probe treats that bytecode as potentially stale and
checks the artifacts for its dependents too. Only an actual load compares
bytecode hashes and drops stale modules.
See Note [Automatically reloading stale linkables] in GHC.Linker.Loader.

Check object paths and record usages for the interpreter's way. Return
the original linkables to loadObjects in GHC.Linker.Loader. It applies
interpLinkable to the original paths when it loads the objects.
-}

{-
Note [Using Byte Code rather than Object Code for Template Haskell]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The `-fprefer-byte-code` flag allows a user to specify that they want to use
byte code (if available) rather than object code for home module dependencies
when executing Template Haskell splices.

Why might you want to use byte code rather than object code?

* Producing object code is much slower than producing byte code (for example if you're using -fno-code)
* Linking many large object files, which happens once per splice, is quite expensive. (#21700)

So we allow the user to choose to use byte code rather than object files if they want to avoid these
two pitfalls.

When using `-fprefer-byte-code` you have to arrange to have the byte code available.
In normal --make mode it will not be produced unless you enable `-fbyte-code-and-object-code`.
See Note [Home module build products] for some more information about that.

The only other place where the flag is consulted is when enabling code generation
with `-fno-code`, which does so to anticipate what decision we will make at the
splice point about what we would prefer.
-}

dieWith :: LinkDepsOpts -> SrcSpan -> SDoc -> IO a
dieWith opts span msg = throwProgramError opts (mkLocMessage MCFatal span msg)

throwProgramError :: LinkDepsOpts -> SDoc -> IO a
throwProgramError opts doc = throwGhcExceptionIO (ProgramError (renderWithContext (ldPprOpts opts) doc))

checkNonStdWay :: LinkDepsOpts -> Interp -> SrcSpan -> IO ()
checkNonStdWay _opts interp _srcspan
  | ldForceDyn _opts = return ()

  | ExternalInterp {} <- interpInstance interp = return ()
    -- with -fexternal-interpreter we load the .o files, whatever way
    -- they were built.  If they were built for a non-std way, then
    -- we will use the appropriate variant of the iserv binary to load them.

-- #if-guard the following equations otherwise the pattern match checker will
-- complain that they are redundant.
#if defined(HAVE_INTERNAL_INTERPRETER)
checkNonStdWay opts _interp srcspan
  | hostFullWays == targetFullWays = return ()
    -- Only if we are compiling with the same ways as GHC is built
    -- with, can we dynamically load those object files. (see #3604)

  | ldObjSuffix opts == normalObjectSuffix && not (null targetFullWays)
  = failNonStd opts srcspan

  | otherwise = return ()
  where
    targetFullWays = fullWays (ldWays opts)

    normalObjectSuffix :: String
    normalObjectSuffix = "o"

data Way' = Normal | Prof | Dyn | ProfDyn

failNonStd :: LinkDepsOpts -> SrcSpan -> IO ()
failNonStd opts srcspan = dieWith opts srcspan $
  text "Cannot load" <+> pprWay' compWay <+>
     text "objects when GHC is built" <+> pprWay' ghciWay $$
  text "To fix this, either:" $$
  text "  (1) Use -fexternal-interpreter, or" $$
  buildTwiceMsg
    where compWay
            | ldWays opts `hasWay` WayDyn && ldWays opts `hasWay` WayProf = ProfDyn
            | ldWays opts `hasWay` WayDyn  = Dyn
            | ldWays opts `hasWay` WayProf = Prof
            | otherwise = Normal
          ghciWay
            | hostIsDynamic && hostIsProfiled = ProfDyn
            | hostIsDynamic = Dyn
            | hostIsProfiled = Prof
            | otherwise = Normal
          buildTwiceMsg = case (ghciWay, compWay) of
            (Normal, Dyn) -> dynamicTooMsg
            (Dyn, Normal) -> dynamicTooMsg
            _ ->
              text "  (2) Build the program twice: once" <+>
                pprWay' ghciWay <> text ", and then" $$
              text "      " <> pprWay' compWay <+>
                text "using -osuf to set a different object file suffix."
          dynamicTooMsg = text "  (2) Use -dynamic-too," <+>
            text "and use -osuf and -dynosuf to set object file suffixes as needed."
          pprWay' :: Way' -> SDoc
          pprWay' way = text $ case way of
            Normal -> "the normal way"
            Prof -> "with -prof"
            Dyn -> "with -dynamic"
            ProfDyn -> "with -prof and -dynamic"
#endif

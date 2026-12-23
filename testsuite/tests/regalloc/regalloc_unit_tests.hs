{-# LANGUAGE ScopedTypeVariables #-}
module Main where

-- Register Allocator Unit Tests
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
--
-- This file contains fine-grained tests of the register allocator
-- ("regalloc"), which maps variables onto real machine registers.
-- These tests require inspection and manipulation
-- of the register allocator's intermediate data structures.
--
-- The tests are enumerated in the "runTests" function--each returns a Bool
-- and runTests simply checks that none returned False.
-- See each test's comments for its invariant.
--
-- If the tests pass it will print "All tests passed", otherwise it will
-- print which ones failed.
--
-- Also note: "on x86" means "as if we were compiling for x86"--this test
-- doesn't actually have to run on any particular architecture.

import qualified GHC.CmmToAsm.Reg.Graph.Stats as Color
import qualified GHC.CmmToAsm.Reg.Linear.Base as Linear
import qualified GHC.CmmToAsm.X86.Instr as X86.Instr
import qualified GHC.CmmToAsm.X86 as X86
import qualified GHC.CmmToAsm.X86.CodeGen as X86.CodeGen
import qualified GHC.CmmToAsm.X86.Regs as X86.Regs
import GHC.CmmToAsm.Monad (initNat, mkNatM_State)
import GHC.CmmToAsm.CFG (getCfg)
import GHC.CmmToAsm.Format (Format(..), ScalarFormat(..), RegWithFormat(..), formatToWidth)
import GHC.CmmToAsm.RegUsage (RegUsage(..), interesting)
import GHC.Cmm.BlockId (blockLbl)
import GHC.Cmm.CLabel (mkForeignLabel, ForeignLabelSource(..))
import GHC.Cmm.Dataflow.Block (blockJoin, blockFromList)
import GHC.Cmm.Dataflow.Label (mkHooplLabel, mapEmpty)
import GHC.Cmm.Utils (ofBlockList)
import GHC.Data.FastString (fsLit)
import qualified GHC.Data.EnumSet as EnumSet
import GHC.Platform
import GHC.Platform.CpuFeatures
import GHC.Types.ForeignCall (CCallConv(..))
import GHC.Driver.Config.Cmm.Parser
import GHC.Driver.Config.CmmToAsm
import GHC.Driver.Config.StgToCmm (initStgToCmmConfig)
import GHC.StgToCmm.Config (stgToCmmAllowAvxFloat256)
import GHC.Driver.Backend (ncgBackend, llvmBackend)
import GHC.Driver.Config.Cmm
import GHC.Driver.Main
import GHC.Driver.Env
import GHC.StgToCmm.CgUtils
import GHC.CmmToAsm
import GHC.CmmToAsm.Config
import GHC.Cmm.Info.Build
import GHC.Cmm.Pipeline
import GHC.Cmm.Parser
import GHC.Cmm.Info
import GHC.Cmm
import GHC.Parser.Errors.Ppr
import GHC.Unit.Module
import GHC.Cmm.DebugBlock
import GHC
import GHC.Driver.Monad
import GHC.Driver.Config.Diagnostic
import GHC.Types.Unique.FM
import GHC.Types.Unique.Supply
import GHC.Types.Unique.DSM
import GHC.Driver.Session
import GHC.Driver.Errors
import GHC.Utils.Error
import GHC.Utils.Logger
import GHC.Utils.Outputable
import GHC.Utils.Panic
import GHC.Types.Basic
import GHC.Unit.Home
import GHC.Unit.Finder
import GHC.Unit.Env
import GHC.Unit.Home.ModInfo
import GHC.Driver.Config.Finder

import GHC.Data.Stream as Stream (collect, yield)

import Data.Typeable
import Data.Maybe
import Control.Monad
import Control.Applicative
import Control.Exception (Exception, throwIO, try, evaluate)
import System.Environment
import System.IO

main :: IO ()
main = do
    [libdir] <- getArgs

    --get a GHC context and run the tests
    runGhc (Just libdir) $ do
        dflags0 <- flip gopt_set Opt_RegsGraph <$> getDynFlags
        --the register allocator's intermediate data
        --structures are usually discarded
        --(in GHC.CmmToAsm.cmmNativeGen) for performance
        --reasons.  To prevent this we need to tell
        --cmmNativeGen we want them printed out even
        --though we ignore stderr in the test configuration.
        let dflags1 = dopt_set dflags0 Opt_D_dump_asm_stats
        setSessionDynFlags dflags1

        dflags <- getDynFlags
        logger <- getLogger
        home_unit <- hsc_home_unit <$> getSession
        reifyGhc $ \_ -> do
            us <- unitTestUniqSupply
            runTests logger home_unit dflags us

    return ()

-- | TODO: Make this an IORef along the lines of Data.Unique.newUnique to add
-- stronger guarantees a UniqSupply won't be accidentally reused
unitTestUniqSupply :: IO UniqSupply
unitTestUniqSupply = mkSplitUniqSupply StgTag


newtype RegAllocTestException = RegAllocTestException String
            deriving (Show, Typeable)

instance Exception RegAllocTestException


-- | a safer assert in the IO monad
-- perform some action if the passed Bool is false
assertOr :: (String -> IO ()) -> String -> Bool -> IO Bool
assertOr alt msg False = alt msg >> return False
assertOr _   msg True  = return True

-- | Raise an exception if the passed Bool is false
assertIO :: String -> Bool -> IO Bool
assertIO = assertOr $ \msg -> void (throwIO . RegAllocTestException $ msg)


-- | compile the passed cmm file and return the register allocator stats
-- ***NOTE*** This function sets Opt_D_dump_asm_stats in the passed
-- DynFlags because it won't work without it.  Handle stderr appropriately.
compileCmmForRegAllocStats
  :: Logger
  -> HomeUnit
  -> DynFlags
  -> FilePath
  -> (NCGConfig ->
        NcgImpl (Alignment, RawCmmStatics) X86.Instr.Instr X86.Instr.JumpDest)
  -> UniqSupply
  -> IO [( Maybe [Color.RegAllocStats (Alignment, RawCmmStatics) X86.Instr.Instr]
        , Maybe [Linear.RegAllocStats])]
compileCmmForRegAllocStats logger home_unit dflags cmmFile ncgImplF us = do
    let ncgImpl = ncgImplF (initNCGConfig dflags thisMod)
    let cmm_config = initCmmConfig dflags

    -- parse the cmm file and output any warnings or errors
    let fake_mod = mkHomeModule home_unit (mkModuleName "fake")
        cmmpConfig = initCmmParserConfig dflags
    (warnings, errors, dparsedCmm) <- parseCmmFile cmmpConfig fake_mod home_unit cmmFile

    let parsedCmm = removeDeterm (fst (fromJust dparsedCmm))

    -- print parser errors or warnings
    let !diag_opts = initDiagOpts dflags
        !print_config = initPsMessageOpts dflags
    mapM_ (printMessages logger print_config diag_opts) [warnings, errors]

    let initTopSRT = emptySRT thisMod
        dus = initDUniqSupply 'u' 0
    (dusb, cmmGroup) <- fmap (\((_, cmm), dusb) -> (dusb, cmm)) $ cmmPipeline logger cmm_config initTopSRT parsedCmm dus

    let profile = targetProfile dflags
    rawCmms <- cmmToRawCmm logger profile (Stream.yield cmmGroup)

    (collectedCmms, dusb2) <- runUDSMT dusb $ mconcat <$> Stream.collect rawCmms

    -- compile and discard the generated code, returning regalloc stats
    mapM (\ (count, thisCmm) ->
        cmmNativeGen logger ncgImpl
            dusb2 dwarfFileIds dbgMap thisCmm count >>=
                (\(_, _, _, _, colorStats, linearStats, _, _) ->
                -- scrub unneeded output from cmmNativeGen
                return (colorStats, linearStats)))
                $ zip [0.. (length collectedCmms)] collectedCmms

    where
          [usa, usb, usc, usd] = take 4 . listSplitUniqSupply $ us
          -- don't need debugging information
          dwarfFileIds = emptyUFM
          dbgMap = debugToMap []
          thisMod = mkModule
                        (stringToUnit . show . uniqFromSupply $ usc)
                        (mkModuleName . show . uniqFromSupply $ usd)


-- | The register allocator should be able to see that each variable only
-- has a dependency on the one before it and that therefore only 1 variable
-- is live after each computation, no spilling needed.
noSpillsCmmFile = "no_spills.cmm"

-- | Run each unit test in this file and notify the user of success or
-- failure.
runTests :: Logger -> HomeUnit -> DynFlags -> UniqSupply -> IO ()
runTests logger home_unit dflags us = do
  testWideVectorPreservation home_unit dflags
  testAvxFloat256Platform home_unit dflags
  res <- testGraphNoSpills logger home_unit dflags noSpillsCmmFile us
  if res then putStrLn "All tests passed."
         else hPutStr stderr "testGraphNoSpills failed!"

-- | Check actual CALL metadata and spill spacing without executing foreign code.
testWideVectorPreservation :: HomeUnit -> DynFlags -> IO ()
testWideVectorPreservation home_unit dflags =
  forM_ [OSLinux, OSMinGW32] $ \os ->
  forM_ [ ([], False, Nothing)
        , ([Feat_AVX], True, Just (8, 32))
        , ([Feat_AVX2], True, Just (8, 32))
        , ([Feat_AVX512F], True, Just (16, 64)) ] $ \(features, wide, spill) ->
  forM_ [(True, False), (False, True)] $ \(graph, iterative) -> do
    let platform = (targetPlatform dflags)
          { platformArchOS = ArchOS ArchX86_64 os, platformWordSize = PW8 }
        config = (initNCGConfig dflags (mkHomeModule home_unit (mkModuleName "VectorPreservation")))
          { ncgPlatform = platform
          , ncgCpuFeatures = initCpuFeatures ArchX86_64 (EnumSet.fromList features)
          , ncgRegsGraph = graph
          , ncgRegsIterative = iterative }
        bid = mkHooplLabel 1
        target = mkForeignLabel (fsLit "vector_clobber") ForeignLabelInThisPackage IsFunction
        convention = ForeignConvention CCallConv [] [] CmmMayReturn
        foreignCall addr = CmmUnsafeForeignCall (ForeignTarget addr convention) [] []
        block = blockJoin (CmmEntry bid GlobalScope)
          (blockFromList [foreignCall (CmmLit (CmmLabel target)), foreignCall (CmmLit (CmmInt 1 W64))])
          (CmmBranch bid)
        cmm = ofBlockList bid [block]
        state = mkNatM_State (initDUniqSupply 'v' 0) 0 config emptyUFM mapEmpty
          (getCfg platform (ncgCfgWeights config) cmm)
        (decls, _) = initNat state (X86.CodeGen.cmmTopCodeGen (CmmProc mapEmpty (blockLbl bid) [] cmm))
        calls = [call | CmmProc _ _ _ (ListGraph blocks) <- decls
                      , BasicBlock _ instrs <- blocks, call@X86.Instr.CALL{} <- instrs]
        expected = map X86.Regs.xmm [0 .. if os == OSMinGW32 && not wide then 5 else 15]
    void $ assertIO "wrong generated CALL width" $
      [actual | X86.Instr.CALL _ _ actual <- calls] == [wide, wide]
    void $ assertIO "wrong ABI vector clobbers" $
      filter (`elem` X86.Regs.callClobberedRegs platform wide) (map X86.Regs.xmm [0..15]) == expected
    forM_ calls $ \call -> do
      let RU _ defs = X86.Instr.regUsageOfInstr platform call
          written = [reg | RegWithFormat reg _ <- defs]
      void $ assertIO "wrong vector CALL clobbers" $
        filter (`elem` written) (map X86.Regs.xmm [0..15]) == filter (interesting platform) expected
    forM_ spill $ \(lanes, bytes) -> do
      let value = RegWithFormat X86.Regs.xmm0 (VecFormat lanes FmtFloat)
          offset slot = case X86.Instr.mkSpillInstr config value 0 slot of
            [X86.Instr.VMOVU _ _ (X86.Instr.OpAddr (X86.Regs.AddrBaseIndex _ _ (X86.Regs.ImmInt n)))] -> n
            _ -> error "expected a floating-point vector spill"
      void $ assertIO "overlapping vector spill slots" $ offset 1 - offset 0 == bytes

-- | Refuse only the new AVX-only path on i386, without a cross compiler.
testAvxFloat256Platform :: HomeUnit -> DynFlags -> IO ()
testAvxFloat256Platform home_unit dflags =
  forM_ [(ArchX86, PW4), (ArchX86_64, PW8)] $ \(arch, wordSize) -> do
    let platform = (targetPlatform dflags)
          { platformArchOS = ArchOS arch OSLinux, platformWordSize = wordSize }
        thisModule = mkHomeModule home_unit (mkModuleName "VectorPlatform")
        flags = dflags { targetPlatform = platform }
    forM_ [(ncgBackend, arch == ArchX86_64), (llvmBackend, True)] $ \(codegen, allowed) -> do
      let config = initStgToCmmConfig (flags { backend = codegen }) thisModule
      void $ assertIO "wrong AVX floating-point backend capability" $
        stgToCmmAllowAvxFloat256 config == allowed
    forM_ [(Feat_AVX, 8, FmtFloat), (Feat_AVX, 4, FmtDouble)
          ,(Feat_AVX2, 8, FmtFloat), (Feat_AVX2, 4, FmtDouble)
          ,(Feat_AVX, 4, FmtFloat), (Feat_AVX, 2, FmtDouble)] $ \(feature, lanes, scalar) -> do
      let config = (initNCGConfig flags thisModule)
            { ncgCpuFeatures = initCpuFeatures arch (EnumSet.fromList [feature]) }
          format = VecFormat lanes scalar
          reject = arch == ArchX86 && feature == Feat_AVX && formatToWidth format == W256
          move = X86.Instr.movInstr config format
            (X86.Instr.OpReg X86.Regs.xmm0) (X86.Instr.OpReg X86.Regs.xmm1)
      outcome <- try (evaluate move) :: IO (Either GhcException X86.Instr.Instr)
      case outcome of
        Left (Sorry message) -> void $ assertIO message $
          reject && message == "256-bit floating-point vectors with AVX but without AVX2 require the x86-64 native code generator."
        Left err -> throwIO err
        Right _ -> void $ assertIO "i386 accepted AVX-only YMM move" (not reject)


-- | To map an unlimited number of abstract variables to a limited number of
-- real registers the allocator is sometimes forced to "spill" data that
-- isn't needed for the next instruction from a register into memory.
-- This is expensive so minimizing spills and reloads is a high priority.
--
-- testGraphNoSpills compiles the passed cmm file using the graph coloring
-- register allocator and asserts that it doesn't contain
-- any spill instructions.  This (very basic) test is for cases where
-- the register allocator should be able to do everything
-- (on x86) in the passed file without any spills or reloads.
--
testGraphNoSpills :: Logger -> HomeUnit -> DynFlags -> FilePath -> UniqSupply -> IO Bool
testGraphNoSpills logger home_unit dflags' path us = do
        colorStats <- fst . concatTupledMaybes <$>
                        compileCmmForRegAllocStats logger home_unit dflags path X86.ncgX86 us

        assertIO "testGraphNoSpills: color stats should not be empty"
                        $ not (null colorStats)

        -- spill, reload, and reg-reg moves for the cmm file we just
        -- compiled
        let srms = foldr (\(a, b, c) (x, y, z) ->
                    (a + x, b + y, c + z)) (0, 0, 0)
                    . mapMaybe extractSRMs $ colorStats

        assertIO
                ("testGraphNoSpills called with " ++ path
                    ++ ": (spill, reload, reg-reg) = " ++ show srms)
                (matchesExpected srms)

    where concatTupledMaybes :: [( Maybe [a], Maybe [b])] -> ([a], [b])
          concatTupledMaybes =
            -- either concat the underlying list or return the accumulator list
            let acc n = maybe n (++ n) in
              foldr (\(as, bs) (xs, ys) -> (acc xs as, acc ys bs)) ([], [])

          dflags = updOptLevel 2 dflags'

          -- discard irrelevant stats
          extractSRMs x = case x of
                                Color.RegAllocStatsColored _ _ _ _ _ _ _ _
                                    rSrms _ -> Just rSrms
                                _ -> Nothing

          matchesExpected (a, b, c) = a == 0 && b == 0

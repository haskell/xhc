test('Dep1', only_ways(['normal']), compile, [''])
test('Dep2', only_ways(['normal']), compile, [''])
test('Dep3', [only_ways(['normal']), js_broken(22364)], compile, [''])
test('KindEqualities', only_ways(['normal']), compile, [''])
test('KindEqualities2', [req_th,only_ways(['normal'])], compile, [''])
test('Rae31', [req_th,only_ways(['normal'])], compile, [''])
test('RAE_T32b', [req_th,only_ways(['normal'])], compile, [''])
test('KindLevels', normal, compile, [''])
test('RaeBlogPost', normal, compile, [''])
test('mkGADTVars', normal, compile, [''])
test('TypeLevelVec',normal,compile, [''])
test('T9632', normal, compile, [''])

# dynamic-paper used to run out of simplifier ticks because of
# infinite inlining, but the new case-depth mechanism cuts that off,
# so it now compiles fine.
#
# Historical notes: The dynamic-paper test fails in the profasm way if we don't increase
# the simplifier tick limit. If we do, we run out of stack
# space. If we increase the stack size enough with -K,
# we run out of simplifier ticks again. This is
# discussed in #11330.
test('dynamic-paper', normal, compile, [''])

test('T11311', normal, compile, [''])
test('T11405', normal, compile, [''])
test('T11241', normal, compile, [''])
test('T11711', normal, compile, [''])
test('CastedConstructorGivens', normal, compile, ['-dcore-lint -dstg-lint'])
test('RaeJobTalk', normal, compile, [''])
test('T11635', normal, compile, [''])
test('T11719', normal, compile, [''])
test('T11966', normal, compile, [''])
test('T12442', normal, compile, [''])
test('T13538', normal, compile, [''])
test('T12176', normal, compile, [''])
test('T14038', normal, compile, [''])
test('T12742', normal, compile, [''])
test('T13910', [req_th], compile, [''])
test('T13938', [req_th, extra_files(['T13938a.hs'])], makefile_test, ['T13938'])
test('T14556', normal, compile, [''])
test('T14720', normal, compile, [''])
test('T14066a', normal, compile, [''])
test('T14749', normal, compile, [''])
test('T14991', normal, compile, [''])
test('DkNameRes', normal, compile, [''])
test('T15346', normal, compile, [''])
test('T15419', normal, compile, [''])
test('T14066h', normal, compile, [''])
test('T15666', normal, compile, [''])
test('T15725', normal, compile, [''])
test('T15743', normalise_version('ghc-internal', 'base'), compile, ['-ddump-types -fprint-explicit-foralls'])
test('InferDependency', normal, compile, [''])
test('T15743e', normalise_version('ghc-internal', 'base'), compile, ['-ddump-types -fprint-explicit-foralls'])
test('T15076c', normal, compile, [''])
test('T15829', normal, compile, [''])
test('T14729', normalise_version('ghc-internal', 'base'), compile, ['-ddump-types -fprint-typechecker-elaboration -fprint-explicit-coercions'])
test('T14729kind', normal, ghci_script, ['T14729kind.script'])
test('T16326_Compile1', normal, compile, [''])
test('T16326_Compile2', normal, compile, [''])
test('T16391a', normal, compile, [''])
test('T16344b', normal, compile, [''])
test('T16347', normal, compile, [''])
test('T18660', normal, compile, [''])
test('T12174', normal, compile, [''])
test('LopezJuan', normal, compile, [''])
test('T25387', normal, compile, [''])
test('T12239', normal, compile, [''])
test('T12088a', normal, compile, [''])
test('T12088b', normal, compile, [''])
test('T12088c', normal, compile, [''])
test('T12088d', normal, compile, [''])
test('T12088e', normal, compile, [''])
test('T12088f', normal, compile, [''])
test('T12088g', normal, compile, [''])
test('T12088i', normal, compile, [''])
test('T12088j', normal, compile, [''])
test('T12088sg1', normal, compile, [''])
test('T12088sg2', normal, compile, [''])
test('T12088sg3', normal, compile, [''])
test('T12088mm1', [extra_files(['T12088mm1_helper.hs'])], multimod_compile, ['T12088mm1', '-v0'])
test('T12088mm2', [extra_files(['T12088mm2_helper.hs'])], multimod_compile, ['T12088mm2', '-v0'])
test('T12088mm3', [extra_files(['T12088mm3_helper.hs'])], multimod_compile, ['T12088mm3', '-v0'])
test('T13790', normal, compile, [''])
test('T14668a', normal, compile, [''])
test('T14668b', normal, compile, [''])
test('T15561', normal, compile, [''])
test('T16410', normal, compile, [''])
test('T16448', normal, compile, [''])
test('T16693', normal, compile, [''])
test('T19611', normal, compile, [''])
test('T20875', normal, compile, [''])
test('T21172', normal, compile, [''])
test('T22257a', normal, compile, [''])
test('T22257b', normal, compile, [''])
test('T25238', normal, compile, [''])
test('T25834', normal, compile, [''])
test('GADTSingletons', normal, compile, [''])
test('NativeNestedSumCapture', normal, compile, [''])
test('NativeDependentResultBinders', normal, compile, [''])
test('NativeTypeLamLargeElim', normal, compile, ['-dcore-lint'])
test('NativeHigherOrderLargeElim', normal, compile, ['-dcore-lint -dstg-lint'])
test('NativeTypeCaseQuote', [req_th, only_ways(['normal'])],
     compile, [config.ghc_th_way_flags])
test('NativeSourceCallQuote', [req_th, only_ways(['normal'])],
     compile, [config.ghc_th_way_flags])

test('NativeSourceCallIface',
     extra_files(['ClosedTableLibrary.hs',
                  'PackedVecLibrary.hs',
                  'NativeMethodAliases.hs',
                  'NativeMethodAliasClient.hs',
                  'NativeLiteralClient.hs',
                  'RetainedSumOperator.hs']),
     makefile_test, ['NativeSourceCallIface'])

test('ImportedSourceTables', normal, compile, [''])
test('ImportedSourceTablesIface', extra_files(['imported_tables/']),
     makefile_test, ['ImportedSourceTablesIface'])
test('ImportedRecordSelector',
     [only_ways(['normal']), extra_files(['imported_record_selector/'])],
     makefile_test, ['ImportedRecordSelector'])
test('ImportedMapRulesProof', normal, compile, ['-O1'])
test('ImportedHomeTables', extra_files(['imported_home/']),
     makefile_test, ['ImportedHomeTables'])
test('NonDTInterfaceTables', extra_files(['NonDTInterfaceTables.hs']),
     makefile_test, ['NonDTInterfaceTables'])
test('DepIfaceSerialization',
     extra_files(['DepIfaceSerialization.hs',
                  'DepIfaceSerializationClient.hs']),
     makefile_test, ['DepIfaceSerialization'])
test('NativeSameModNonStructuralOpen', normal, compile, ['-dcore-lint -dstg-lint'])
test('NativeRetainedTypeDomain', normal, compile, [''])

test('NoPolyKindsOpenFamMatchability',
     [extra_files(['NoPolyKindsOpenFamMatchabilityA.hs'])],
     multimod_compile, ['NoPolyKindsOpenFamMatchability', '-v0 -dcore-lint'])
test('DefunKindSynonymMatchability', normal, compile, ['-dcore-lint'])
test('PromotedConCallbackMatchability', normal, compile, ['-dcore-lint'])
test('ForeachConCallbackMatchability', normal, compile, ['-O1 -dcore-lint'])
test('LinearPolyMultSumCase', normal, compile, ['-O1 -dcore-lint'])
test('OpenFamBinderKindMatchability', normal, compile, ['-dcore-lint'])
test('FindSatArityCoercedResult', normal, compile, ['-O1 -dcore-lint'])
test('PromotedConKindArrowMatchability', normal, compile, ['-O1 -dcore-lint'])
test('NativeSourceTypeApp',
     [extra_files(['NativeSourceTypeAppProv.hs'])],
     multimod_compile, ['NativeSourceTypeApp', '-v0 -dcore-lint'])
test('NativePolymorphicNegativeNumeral',
     [only_ways(['normal']), extra_files(['NativePolymorphicNegativeNumeralProvider.hs'])],
     multimod_compile, ['NativePolymorphicNegativeNumeral', '-v0 -fno-zap-coercions -dcore-lint -dstg-lint'])
test('NativeTotalityWarnings', normal, compile, ['-Wnon-total'])
test('NativeTotalityAccepted', normal, compile, ['-Werror=non-total'])
test('NativeTotalityLargeElim', normal, compile, ['-Werror=non-total'])
test('NativeTotalityIface',
     extra_files(['NativeTotalityIface.hs', 'NativeTotalityIfaceClient.hs',
                  'NativeTotalityIfacePlain.hs']),
     makefile_test, ['NativeTotalityIface'])
test('TotalityThreadPreserver', normal, makefile_test, ['TotalityThreadPreserver'])
test('NativeTotalityRecomp',
     extra_files(['NativeTotalityRecomp.hs', 'NativeTotalityRecompProvA.hs',
                  'NativeTotalityRecompProvB.hs']),
     makefile_test, ['NativeTotalityRecomp'])
test('NativeTypeRhsLocalBinds', normal, compile, [''])
test('NativeSourceFamilyConParam', normal, compile, ['-dcore-lint'])
test('NativeRuleFreeIdentity',
     [extra_files(['NativeRuleFreeIdentityProv.hs'])],
     multimod_compile, ['NativeRuleFreeIdentity', '-v0 -O1'])
test('NativeEtaReducedLargeElim', normal, compile, ['-dcore-lint'])
test('NativeCaseFieldLargeElim', normal, compile, ['-dcore-lint'])
test('NativeStagedCalleeTable', normal, compile, ['-dcore-lint'])
test('NativeIdentityOverApplied', normal, compile, ['-dcore-lint'])
test('NativeComposeTypeCallback', normal, compile, ['-dcore-lint'])
test('NativeEtaPartialCall', normal, compile, ['-dcore-lint'])
test('NativeOpenFunctionOperand', normal, compile, ['-dcore-lint'])
test('NativeLargeElimCatchAll', normal, compile, ['-dcore-lint'])
test('NativeLetOneOperandAlias', normal, compile, ['-dcore-lint'])
test('NativeGeneratedInaccessible', normal, compile, ['-Winaccessible-code'])
test('NativeGeneratedInaccessibleLowered', normal, compile, ['-Winaccessible-code -fno-show-error-context'])
test('NativeClosedCharResult', normal, compile, [''])
test('NativeClosedCharRigid', normal, compile, [''])
test('NativeClosedCompoundListBottom', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/NativeClosedCompoundListsLib.hs'])], multimod_compile, ['NativeClosedCompoundListBottom', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedCompoundListUnsupported', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/NativeClosedCompoundListsLib.hs'])], multimod_compile, ['NativeClosedCompoundListUnsupported', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedEnumAbstract', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/NativeClosedEnumA.hs'])], multimod_compile, ['NativeClosedEnumAbstract', '-O1 -v0 ' + config.ghc_th_way_flags])
test('NativeClosedEnumField', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/NativeClosedEnumA.hs'])], multimod_compile, ['NativeClosedEnumField', '-O1 -v0 ' + config.ghc_th_way_flags])
test('NativeClosedEnumOperand', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/NativeClosedEnumA.hs'])], multimod_compile, ['NativeClosedEnumOperand', '-O1 -v0 ' + config.ghc_th_way_flags])
test('NativeClosedEnumPartial', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/NativeClosedEnumA.hs'])], multimod_compile, ['NativeClosedEnumPartial', '-O1 -v0 ' + config.ghc_th_way_flags])
test('NativeClosedExpanding', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/NativeClosedEnumA.hs'])], multimod_compile, ['NativeClosedExpanding', '-O1 -v0 ' + config.ghc_th_way_flags])
test('NativeClosedIndexFamily', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_fail/NativeClosedIndexFailures.hs', '../should_fail/IndexedVec.hs'])], multimod_compile, ['NativeClosedIndexFamily', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedIndexHidden', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_fail/NativeClosedIndexFailures.hs', '../should_fail/IndexedVec.hs'])], multimod_compile, ['NativeClosedIndexHidden', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedIndexedContext', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_fail/NativeClosedIndexedContextLib.hs'])], multimod_compile, ['NativeClosedIndexedContext', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedIndexedPartial', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_fail/IndexedMark.hs'])], multimod_compile, ['NativeClosedIndexedPartial', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedLazyParcelDemand', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_fail/LazyParcel.hs'])], multimod_compile, ['NativeClosedLazyParcelDemand', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedLazyParcelEscape', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_fail/LazyParcel.hs'])], multimod_compile, ['NativeClosedLazyParcelEscape', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedOtherEither', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/NativeClosedChoiceLib.hs'])], multimod_compile, ['NativeClosedOtherEither', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedPresentBottom', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/NativeClosedChoiceLib.hs'])], multimod_compile, ['NativeClosedPresentBottom', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedSomeVecIndexVisibility', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_fail/NativeClosedWitnessFailures.hs', '../should_fail/IndexedVec.hs', '../should_fail/ExistentialVec.hs'])], multimod_compile, ['NativeClosedSomeVecIndexVisibility', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedUnsupportedAlternative', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/NativeClosedChoiceLib.hs'])], multimod_compile, ['NativeClosedUnsupportedAlternative', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedWitnessMismatch', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_fail/NativeClosedWitnessFailures.hs', '../should_fail/IndexedVec.hs', '../should_fail/ExistentialVec.hs'])], multimod_compile, ['NativeClosedWitnessMismatch', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedWitnessMissing', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_fail/NativeClosedWitnessFailures.hs', '../should_fail/IndexedVec.hs', '../should_fail/ExistentialVec.hs'])], multimod_compile, ['NativeClosedWitnessMissing', '-v0 ' + config.ghc_th_way_flags])
test('NativeSourceFieldCoverage', normal, compile, [''])
test('NativeSourceLengthRecursion', normal, compile, [''])
test('NativeSourceProductRecursion', extra_files(['../should_compile/PackedVecLibrary.hs']), multimod_compile, ['NativeSourceProductRecursion', '-v0 -fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeSourceTablePartial', normal, compile, [''])
test('NativeClosedBatchBadWitness', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/ExistentialVec.hs', '../should_run/IndexedVec.hs', '../should_run/WitnessedBatch.hs', '../should_run/RectangularTable.hs', '../should_fail/NativeClosedBatchWrongWitnessLib.hs'])], multimod_compile, ['NativeClosedBatchBadWitness', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedBatchClassEvidence', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/ExistentialVec.hs', '../should_run/IndexedVec.hs', '../should_run/WitnessedBatch.hs', '../should_run/RectangularTable.hs', '../should_fail/NativeClosedBatchWrongWitnessLib.hs'])], multimod_compile, ['NativeClosedBatchClassEvidence', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedBatchDemandTail', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/ExistentialVec.hs', '../should_run/IndexedVec.hs', '../should_run/WitnessedBatch.hs'])], multimod_compile, ['NativeClosedBatchDemandTail', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedBatchEqualityEvidence', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/ExistentialVec.hs', '../should_run/IndexedVec.hs', '../should_run/WitnessedBatch.hs', '../should_run/RectangularTable.hs', '../should_fail/NativeClosedBatchWrongWitnessLib.hs'])], multimod_compile, ['NativeClosedBatchEqualityEvidence', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedBatchHiddenRejects', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/ExistentialVec.hs', '../should_run/IndexedVec.hs', '../should_run/WitnessedBatch.hs', '../should_run/RectangularTable.hs'])], multimod_compile, ['NativeClosedBatchHiddenRejects', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedBatchNestedField', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/ExistentialVec.hs', '../should_run/IndexedVec.hs', '../should_run/WitnessedBatch.hs', '../should_run/RectangularTable.hs', '../should_fail/NativeClosedBatchWrongWitnessLib.hs'])], multimod_compile, ['NativeClosedBatchNestedField', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedBatchUnsupportedField', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/ExistentialVec.hs', '../should_run/IndexedVec.hs', '../should_run/WitnessedBatch.hs', '../should_run/RectangularTable.hs', '../should_fail/NativeClosedBatchWrongWitnessLib.hs'])], multimod_compile, ['NativeClosedBatchUnsupportedField', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedComputedPairRepeatPartial', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/ComputedPair.hs'])], multimod_compile, ['NativeClosedComputedPairRepeatPartial', '-v0 -fomit-interface-pragmas -fno-write-if-simplified-core -fenable-rewrite-rules -Wno-inline-rule-shadowing ' + config.ghc_th_way_flags])
test('NativeGadtImplicitSourcePartialFail', normal, compile, [''])
test('NativeLocalBooleanResultStagingFail', normal, compile, [''])
test('NativeLocalOpenStrict', normal, compile, [''])
test('NativeLocalOpenTermCycle', normal, compile, [''])
test('NativeOpenBuildDepthFail', extra_files(['../should_run/OpenBuildWorker.hs', '../should_run/NativeOpenBuildControls.hs']), multimod_compile, ['NativeOpenBuildDepthFail', '-v0 -freduction-depth=110'])
test('NativeOpenBuildHiddenFail', extra_files(['../should_run/OpenBuildWorker.hs', '../should_run/NativeOpenBuildControls.hs']), multimod_compile, ['NativeOpenBuildHiddenFail', '-v0'])
test('NativeOpenBuildStrictFail', extra_files(['../should_run/OpenBuildWorker.hs', '../should_run/NativeOpenBuildControls.hs']), multimod_compile, ['NativeOpenBuildStrictFail', '-v0'])
test('NativeOpenConcreteGuardedListStrictFail', extra_files(['../should_fail/NativeOpenConcreteGuardedListStrictLib.hs']), multimod_compile, ['NativeOpenConcreteGuardedListStrictFail', '-v0 -fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeOpenInstalledAppendBadWorkersFail', extra_files(['../should_fail/NativeOpenInstalledAppendBadWorkers.hs']), multimod_compile, ['NativeOpenInstalledAppendBadWorkersFail', '-v0 -O2 -fomit-interface-pragmas'])
test('NativeOpenInstalledDropWhileStrictFail', extra_files(['../should_run/NativeOpenSpanShapes.hs']), multimod_compile, ['NativeOpenInstalledDropWhileStrictFail', '-v0'])
test('NativeOpenInstalledDropWhileWalkFail', extra_files(['../should_fail/NativeOpenInstalledDropWhileBadWalks.hs']), multimod_compile, ['NativeOpenInstalledDropWhileWalkFail', '-v0 -O2'])
test('NativeOpenUserGuardedTailFail', extra_files(['../should_fail/NativeOpenUserGuardedTailStrictLib.hs']), multimod_compile, ['NativeOpenUserGuardedTailFail', '-v0 -fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeSizeListNoDescentFail', extra_files(['../should_run/PreludeMapLengthSize.hs', '../should_run/NativeSizeListNoDescentSource.hs']), multimod_compile, ['NativeSizeListNoDescentFail', '-v0'])
test('NativeVoidAbsurdMissingRow', normal, compile, [''])
test('NativeOpaqueUncertifiedCalls', normal, compile, ['-O2 -dcore-lint'])
test('NativeOpenTypeOperands', normal, compile, ['-dcore-lint'])
test('NativeClosedCallBootRule', [req_interp, only_ways(['normal'])],
     compile, ['-O1 -package containers ' + config.ghc_th_way_flags])
# An exported large elimination publishes its table, whatever the export
# list says about its types. See Note [Export lists and published tables].
test('NativeLargeElimHiddenConsRec', normal, compile, [''])
test('NativeLargeElimHiddenConsCli', extra_files(['NativeLargeElimHiddenConsCli_Prov.hs']), multimod_compile, ['NativeLargeElimHiddenConsCli', '-v0'])
test('NativeLargeElimSameModHiddenCons', normal, compile, [''])
test('NativeLargeElimHiddenRhsCli', extra_files(['NativeLargeElimHiddenRhsCli_Prov.hs']), multimod_compile, ['NativeLargeElimHiddenRhsCli', '-v0'])
test('NativeLargeElimHiddenClosRec', normal, compile, [''])
test('NativeMutualLargeElimUnexportedRhs', normal, compile, [''])
test('NativeJointLargeElimOrdinary', normal, compile, ['-XGHC2024'])
test('NativeLargeElimHiddenRhsRec', req_th, compile, [''])
test('NativeNonRecIndexed',
     [extra_files(['NativeNonRecIndexedProv.hs'])],
     multimod_compile, ['NativeNonRecIndexed', '-v0 -dcore-lint'])
test('NativeIndexedAccumulator', normal, compile, ['-dcore-lint'])
test('NativeIndexedCallbackAccum',
     [extra_files(['NativeIndexedCallbackAccumProv.hs'])],
     multimod_compile, ['NativeIndexedCallbackAccum', '-v0 -dcore-lint'])
test('NativeUncalledColumn',
     [extra_files(['NativeUncalledColumnProv.hs'])],
     multimod_compile, ['NativeUncalledColumn', '-v0 -dcore-lint'])
test('NativeRetainedGivenCongruence', normal, compile, ['-dcore-lint'])
test('NativeUnrecognizedModifiersFlag', normal, compile, ['-Werror -Wno-unrecognized-modifiers'])
test('NativeNullaryForwardingFamily', normal, compile, [''])
test('NativeModifierKindVariable', normal, compile, [''])
test('NativeCheckedClosureLocalLookupFail', normal, compile, [''])
test('NativeLocalBooleanResultAbstractFail', normal, compile, [''])
test('NativePolyNestedHiddenCon', normal, compile, [''])
test('NativeSameModHideLookupCon', normal, compile, [''])
test('NativeSameModHideTermCon', normal, compile, [''])
test('NativeSameModHideUCtxCon', normal, compile, [''])
test('NativeClosedCallRuleControl',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['../should_fail/NativeClosedRuleNat.hs', '../should_fail/NativeClosedRuleId.hs',
                   '../should_fail/NativeClosedRuleName.hs'])],
     multimod_compile, ['NativeClosedCallRuleControl', '-v0 -O1 ' + config.ghc_th_way_flags])

# See Note [Exporting function bodies] in GHC.Tc.Gen.SourceTable.
test('NativeBodyExport',
     [extra_files(['NativeBodyExportProv.hs', 'NativeBodyExportReexport.hs',
                   'NativeBodyExportNoList.hs'])],
     multimod_compile, ['NativeBodyExport', '-v0 -dcore-lint'])
test('NativeBodyExportPlainImport',
     [extra_files(['NativeBodyExportProv.hs'])],
     multimod_compile, ['NativeBodyExportPlainImport', '-v0 -dcore-lint -Wno-missing-body-imports'])
test('NativeBodyExportH2010',
     [extra_files(['NativeBodyExportProv.hs'])],
     multimod_compile, ['NativeBodyExportH2010', '-v0 -O1 -dcore-lint'])
test('NativeBodyExportRecomp',
     [extra_files(['NativeBodyExportProv.hs', 'NativeBodyExportReexport.hs',
                   'NativeBodyExportRecompClient.hs'])],
     makefile_test, ['NativeBodyExportRecomp'])
test('NativeMatchabilityPolyFamily', normal, compile, ['-dcore-lint'])
test('NativePmcRetainedGivens', normal, compile, [''])
test('NativeRetainedReflGiven', normal, compile, ['-dcore-lint'])
test('NativePromotedRetainedField', normal, compile, ['-dcore-lint'])
test('NativeNamedSiblingDeclField', extra_files(['../should_run/PackedVecLibrary.hs']), multimod_compile, ['NativeNamedSiblingDeclField', '-v0'])
# See Note [Exporting function bodies] in GHC.Tc.Gen.SourceTable.
test('NativeBodyExportWarn', [extra_files(['NativeBodyExportWarnProv.hs'])],
     multimod_compile, ['NativeBodyExportWarn', '-v0'])
test('NativeBodyExportWarnNone', normal, compile, [''])
test('NativeBodyExportWarnNoList', [extra_files(['NativeBodyExportWarnProv.hs'])],
     multimod_compile, ['NativeBodyExportWarnNoList', '-v0'])
test('NativeBodyExportWarnH2010', normal, compile, [''])
test('NativeBodyImportWarn', [extra_files(['NativeBodyExportProv.hs'])],
     multimod_compile, ['NativeBodyImportWarn', '-v0'])
test('NativeBodyImportWarnClosed',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['../should_run/NativeBodyExportClosedProv.hs'])],
     multimod_compile, ['NativeBodyImportWarnClosed', '-v0 ' + config.ghc_th_way_flags])
test('NativeBodyImportWarnNone', [extra_files(['NativeBodyImportWarnProv.hs'])],
     multimod_compile, ['NativeBodyImportWarnNone', '-v0'])
test('NativeBodyImportMinimal',
     [extra_files(['NativeBodyExportProv.hs', 'NativeBodyImportWarn.hs'])],
     makefile_test, ['NativeBodyImportMinimal'])
test('NativeLambdaCapturesPolyFunction', normal, compile, ['-dcore-lint'])
test('NativeCallSpineGiven', normal, compile, ['-dcore-lint'])
test('NativeEmptyCaseWildcardRows', normal, compile, ['-Werror=incomplete-patterns -Werror=inaccessible-code'])
test('NativeDependentCaseUnreachableNil', normal, compile, ['-Werror=incomplete-patterns -Werror=overlapping-patterns'])
test('NativePartialRetainedClosed', normal, compile, ['-Werror=overlapping-patterns -Werror=inaccessible-code'])
test('NativePartialRetainedStuck', normal, compile, ['-Werror=overlapping-patterns -Werror=inaccessible-code'])
# See Note [Nested contexts in constructor signatures without DependentTypes]
# in GHC.Rename.Module.
test('GadtNestedContextStockOk', normal, compile, [''])
# See Note [Implicitly quantified functions] in GHC.Tc.Gen.HsType.
test('NativeImplicitFunctionTrap', normal, compile, [''])
test('NativeImplicitFunctionDepMult', normal, compile, [''])
test('NativeImplicitFunctionNone', normal, compile, [''])
test('NativeImplicitFunctionH2010', normal, compile, [''])
test('NativeTableLocalInstanceType', normal, compile, ['-dcore-lint'])
test('RetainedFieldEqStep', normal, compile, ['-dcore-lint'])
test('RetainedFieldEqCmpB', normal, compile, ['-dcore-lint'])
test('RetainedFieldEqCmp', normal, compile, ['-dcore-lint'])
test('RetainedFieldEqCoverage', normal, compile, ['-dcore-lint'])
test('RetainedResultComputed', normal, compile, ['-dcore-lint'])
test('RetainedFieldEqInterior', normal, compile, ['-dcore-lint'])
test('TerminatingNominal', normal, compile, ['-dcore-lint -Wnon-total -Wterminating-pragmas'])
test('TerminatingNoDependentTypes', normal, compile, [''])
test('TerminatingStlcEval', normal, compile, ['-dcore-lint'])
test('EarlyClosureInlinedHelper', normal, compile, ['-dcore-lint'])
test('EarlyClosureInlinedHelperO1', extra_files(['EarlyClosureInlinedHelper.hs']), multimod_compile, ['EarlyClosureInlinedHelper', '-v0 -O1 -dcore-lint'])
test('EarlyClosureInlinedHelperO2', extra_files(['EarlyClosureInlinedHelper.hs']), multimod_compile, ['EarlyClosureInlinedHelper', '-v0 -O2 -dcore-lint'])
test('RetainedFieldExistential', normal, compile, ['-dcore-lint'])
test('RetainedFieldTeleCoverage', normal, compile, ['-dcore-lint'])
test('EarlyClosureCalleeIface', normal, compile, ['-dcore-lint'])
test('EarlyClosureCalleeIfaceData', normal, compile, ['-dcore-lint'])
test('EarlyClosureCalleeIfaceDataO1', extra_files(['EarlyClosureCalleeIfaceData.hs']), multimod_compile, ['EarlyClosureCalleeIfaceData', '-v0 -O1 -dcore-lint'])
test('EarlyClosureCalleeIfaceOpen', normal, compile, ['-dcore-lint'])
test('EarlyClosureNoCalleeIface', normal, compile, ['-dcore-lint'])
test('EarlyClosureCalleeIfaceImporter', extra_files(['EarlyClosureCalleeIfaceProvider.hs']), multimod_compile, ['EarlyClosureCalleeIfaceImporter', '-v0 -dcore-lint'])
test('IndexGivenPmcDirect', normal, compile, ['-dcore-lint -Werror=incomplete-patterns'])
test('IndexGivenPmcField', normal, compile, ['-dcore-lint -Werror=incomplete-patterns'])
test('IndexGivenCoerce', normal, compile, ['-dcore-lint'])
test('IndexGivenOrder', normal, compile, ['-dcore-lint'])
test('IndexGivenOrientation', normal, compile, ['-dcore-lint'])
test('NativePreludeRulesProof', normal, compile, ['-O1 -dcore-lint'])
test('NativeMapWitnessInferenceFresh', extra_files(['../should_run/NativeMapWitnessLib.hs']), multimod_compile, ['NativeMapWitnessInferenceFresh', '-v0 -O1'])
test('NativeMixedRetainedWitnessEquality', extra_files(['NativeMixedRetainedWitnessTier.hs']),
     multimod_compile, ['NativeMixedRetainedWitnessEquality', '-v0 -Werror=incomplete-patterns'])
test('NativeOpenInstalledDropWhileRules', extra_files(['../should_run/PreludeMapLengthSize.hs', '../should_run/PreludeMapLengthSource.hs', '../should_run/PreludeFilterSource.hs', '../should_run/PreludeFilterLengthProof.hs', '../should_run/PreludeFilterRuntime.hs', '../should_run/PreludeTakeWhile.hs']), multimod_compile, ['NativeOpenInstalledDropWhileRules', '-v0'])
test('NativeOpenInstalledAppendRules', extra_files(['../should_run/PreludeMapLengthSize.hs', '../should_run/PreludeMapLengthSource.hs', '../should_run/PreludeMapLengthProof.hs', '../should_run/PreludeAppendLengthSource.hs']), multimod_compile, ['NativeOpenInstalledAppendRules', '-v0'])
test('NativeListIntLiteral', normal, compile, ['-dcore-lint'])
test('NativeDepCaseKindDependent', normal, compile, ['-dcore-lint'])
test('NativeIndexPathThroughCon', normal, compile, ['-dcore-lint'])
test('NativeDepCaseKindDependentPrice', normal, compile, ['-dcore-lint -Wincomplete-patterns'])
test('NativeFoldrEmptyList', normal, compile, ['-dcore-lint'])
test('NativeFoldrEmptyListO1', [extra_files(['NativeFoldrEmptyList.hs'])], multimod_compile, ['NativeFoldrEmptyList', '-v0 -O1 -dcore-lint'])
test('NativeStringLiteralKind', normal, compile, ['-dcore-lint'])
test('RetainedConFlatFields', normal, compile, ['-dcore-lint'])
test('RetainedConFlatFieldsClient',
     [extra_files(['RetainedConFlatFields.hs'])],
     multimod_compile, ['RetainedConFlatFieldsClient', '-v0 -O0 -dcore-lint'])
test('RetainedConFlatFieldsClientO1',
     [only_ways(['normal']), extra_files(['RetainedConFlatFields.hs', 'RetainedConFlatFieldsClient.hs'])],
     multimod_compile, ['RetainedConFlatFieldsClient', '-v0 -O1 -dcore-lint'])
test('RetainedConFlatFieldsClientO2',
     [only_ways(['normal']), extra_files(['RetainedConFlatFields.hs', 'RetainedConFlatFieldsClient.hs'])],
     multimod_compile, ['RetainedConFlatFieldsClient', '-v0 -O2 -dcore-lint'])
test('RetainedTeleSpecConstr', [extra_files(['RetainedTeleSpecConstrDefs.hs'])], multimod_compile, ['RetainedTeleSpecConstr', '-v0 -O2 -dcore-lint -Wno-unusable-unpack-pragmas'])
test('CoerceToVDQUnmatchable', normal, compile, ['-dlint'])
test('SimplifierFloatRetainedArgLint', normal, compile, ['-O2 -dcore-lint'])
test('FloatOutBottomCoercionOrderLint', normal, compile, ['-O2 -dcore-lint'])
test('TotalityListIndexNonPositive', normal, compile, ['-Werror=non-positive-datatypes'])
test('TotalityHigherOrderContainerPositivity', normal, compile, ['-Werror=non-positive-datatypes'])
test('WriteTotalityUnexported', normal, compile, ['-fwrite-interface -fwrite-totality'])
test('PromotedRetainedGadtTypeable', normal, compile, ['-O0 -dcore-lint'])
test('ClosedEvalRetainedCtor',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['ClosedEvalRetainedCtorDefs.hs'])],
     multimod_compile, ['ClosedEvalRetainedCtor', '-v0 -O0 -dcore-lint ' + config.ghc_th_way_flags])
test('SameModuleIndexedHelper',
     [extra_files(['SameModuleIndexedHelperDefs.hs', 'SameModuleIndexedHelperLib.hs'])],
     multimod_compile, ['SameModuleIndexedHelper', '-v0 -O0 -dcore-lint'])
test('NonRecPolyAppIndex',
     [extra_files(['NonRecPolyAppIndexDefs.hs'])],
     multimod_compile, ['NonRecPolyAppIndex', '-v0 -O0 -dcore-lint'])
test('NestedPatternFailJoin', normal, compile, ['-O0 -dcore-lint'])
test('SameModuleWrapperCert', normal, compile, ['-O0 -dcore-lint'])
test('NativeLocalListAccumulatorRevRules', normal, compile, ['-O2 -fenable-rewrite-rules'])
test('MutRecIndexedCert',
     [extra_files(['MutRecIndexedCertDefs.hs'])],
     multimod_compile, ['MutRecIndexedCert', '-v0 -O2 -dcore-lint'])
test('KindPolyRetained',
     [extra_files(['KindPolyRetainedDefs.hs'])],
     multimod_compile, ['KindPolyRetained', '-v0 -O2 -dcore-lint'])
test('TopLevelConstantIndex',
     [extra_files(['TopLevelConstantIndexProv.hs', 'TopLevelConstantIndexPlain.hs'])],
     multimod_compile, ['TopLevelConstantIndex', '-v0 -O2 -dcore-lint'])
test('ImportedTermOnlyCallee',
     [extra_files(['ImportedTermOnlyCalleeProv.hs'])],
     multimod_compile, ['ImportedTermOnlyCallee', '-v0 -O2 -dcore-lint'])
test('VdqResultPeel', normal, compile, ['-O0 -dcore-lint'])
test('IsoPolyRetainedInfer', normal, compile, ['-O2 -dcore-lint'])
test('IsoBimapRetained', normal, compile, ['-O2 -dcore-lint'])
test('TotalityTerminatingAssume',
     [extra_files(['TotalityTerminatingAssumeProv.hs'])],
     multimod_compile, ['TotalityTerminatingAssume', '-v0 -fwrite-interface -fwrite-totality -Werror=non-total-bindings -Werror=non-positive-datatypes'])
test('TotalityWellFoundedAcc', normal, compile, ['-Werror=non-total'])
test('TotalityWellFoundedClosed',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['TotalityWellFoundedClosed.hs', 'TotalityWellFoundedClosedProofs.hs'])],
     makefile_test, ['TotalityWellFoundedClosed ghcThWayFlags="' + config.ghc_th_way_flags + '"'])
test('TotalityDeadEndImport',
     [extra_files(['TotalityDeadEndImportProv.hs'])],
     multimod_compile, ['TotalityDeadEndImport', '-v0 -O1 -fwrite-interface -fwrite-totality -Werror=non-total'])
test('TotalityInstances', normal, compile, ['-Werror=non-total'])
test('TotalityInstancesCrossMod',
     [extra_files(['TotalityInstancesCrossModProv.hs'])],
     multimod_compile, ['TotalityInstancesCrossMod', '-v0 -fwrite-interface -fwrite-totality -Werror=non-total'])
test('TotalityDependentMatch', normal, compile, ['-Werror=non-total'])
test('TotalityOccurs', normal, compile, ['-XGHC2024 -dcore-lint -dstg-lint -Werror=incomplete-patterns -Werror=inaccessible-code -Werror=overlapping-patterns'])
test('TotalityOccursPolyKind', normal, compile, ['-XGHC2024 -dcore-lint -dstg-lint -Werror=incomplete-patterns -Werror=inaccessible-code -Werror=overlapping-patterns'])
test('TotalityNestedEq', normal, compile, ['-XGHC2024 -dcore-lint -dstg-lint -Werror=non-total -Werror=incomplete-patterns -Werror=inaccessible-code -Werror=overlapping-patterns'])
test('TotalityPragmasOk', normal, compile, ['-Werror=non-total'])
test('TotalityPragmasNoDependentTypes', normal, compile, ['-Wunrecognised-pragmas'])
test('TotalityDeprecatedFlag', normal, compile, ['-Wtotality'])
test('NativeIndexedFinStrictData', normal, compile, ['-XStrictData -O2 -dcore-lint'])
test('NativeTypeCaseRetainedConThBang',
     [req_interp, req_rts_linker, only_ways(['normal'])],
     compile, ['-O0 -dcore-lint ' + config.ghc_th_way_flags])
test('SubstTyInvalidNativeHead', normal, compile, ['-O2 -dcore-lint'])
test('TwoIndexGadtForeach',
     [extra_files(['TwoIndexGadtForeachDefs.hs'])],
     multimod_compile, ['TwoIndexGadtForeach', '-v0 -O2 -dcore-lint'])
test('ThickFinSubtermCert',
     [extra_files(['ThickFinSubtermCertProv.hs'])],
     multimod_compile, ['ThickFinSubtermCert', '-v0 -O2 -dcore-lint'])
test('ThReifyFamilyKind',
     [req_th, req_interp, req_rts_linker, only_ways(['normal'])],
     compile, [config.ghc_th_way_flags])
test('ThReifyFamilyKindLegacy',
     [req_th, req_interp, req_rts_linker, only_ways(['normal'])],
     compile, [config.ghc_th_way_flags])
test('ThReifyKindIndex',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['ThReifyKindIndexLib.hs'])],
     multimod_compile, ['ThReifyKindIndex', '-v0 -O0 -dcore-lint ' + config.ghc_th_way_flags])
test('LetDotDependent', normal, compile, ['-O2 -dcore-lint'])
test('StrictRetainedCon',
     [extra_files(['StrictRetainedConDefs.hs'])],
     multimod_compile, ['StrictRetainedCon', '-v0 -O2 -dcore-lint'])
test('TopLevelConstantTypeMismatch',
     [only_ways(['normal']), extra_files(['TopLevelConstantTypeMismatchDef.hs'])],
     multimod_compile, ['TopLevelConstantTypeMismatch', '-v0'])
test('NativeTypeCaseOpenMissingCatchAll', normal, compile, ['-Wincomplete-patterns'])
test('SpecConstrRetainedJoinLint', [only_ways(['normal'])], compile, ['-O2 -dcore-lint'])
test('LiberateCaseRetainedBinderLint', [only_ways(['normal'])], compile, ['-O2 -dcore-lint'])
test('ForeachLinearArgDesugarLint', [only_ways(['normal'])], compile, ['-O2 -dcore-lint'])
test('DepPairInType', [only_ways(['normal'])], compile, ['-O0 -dcore-lint'])
test('TotalityExistentialPositive', [only_ways(['normal'])], compile, ['-O0 -fno-code -Werror=non-positive-datatypes'])
test('TotalityForeachSubterm', [only_ways(['normal'])], compile, ['-O0 -fno-code -Werror=non-total-bindings'])
test('TotalityLargeAdtSct', [only_ways(['normal'])], compile, ['-O0 -fno-code -Werror=non-total-bindings'])
test('CmpTypeLitsLaws', normal, compile, ['-O2 -dcore-lint'])
test('PartialPromotedCtorIface',
     [extra_files(['PartialPromotedCtorIfaceDefs.hs'])],
     multimod_compile, ['PartialPromotedCtorIface', '-v0 -O2 -dcore-lint'])
test('OpaquePromotedCtorIface',
     [extra_files(['OpaquePromotedCtorIfaceDefs.hs', 'OpaquePromotedCtorIface.hs'])],
     makefile_test, ['OpaquePromotedCtorIface'])
test('PromotedRetainedCon',
     [extra_files(['PromotedRetainedConLib.hs'])],
     multimod_compile, ['PromotedRetainedCon', '-v0 -O2 -dcore-lint'])
test('NativeRetainedScrutineeUncertified',
     [extra_files(['../should_run/NativeRetainedScrutineePolyProvider.hs'])],
     multimod_compile, ['NativeRetainedScrutineeUncertified', '-v0 -O2 -dcore-lint'])
test('DependentUninterpEquations', [only_ways(['normal'])], compile, ['-O2 -dcore-lint'])
test('UninterpDepFun', normal, compile, ['-O2 -dcore-lint'])
test('UninterpDepFunImport',
     [extra_files(['UninterpDepFunProv.hs', 'UninterpDepFunMid.hs'])],
     multimod_compile, ['UninterpDepFunImport', '-v0 -O2 -dcore-lint'])
test('PatSynVisForAll', normal, compile, ['-O2 -dcore-lint'])
test('DependentUnliftedKinds',
     [only_ways(['normal']), extra_files(['DependentUnliftedKindsProvider.hs'])],
     multimod_compile, ['DependentUnliftedKinds', '-v0 -O2 -dcore-lint'])
test('DependentPromotedLiterals',
     [only_ways(['normal']), extra_files(['DependentPromotedLiteralsProvider.hs'])],
     multimod_compile, ['DependentPromotedLiterals', '-v0 -O2 -dcore-lint'])
test('DependentPromoteRetainedTele',
     [extra_files(['DependentPromoteRetainedTeleLib.hs'])],
     multimod_compile, ['DependentPromoteRetainedTele', '-v0 -O2 -dcore-lint'])
test('UnpackEqRetained', [only_ways(['normal'])], compile, ['-O1 -dcore-lint'])
test('UnpackEqRetainedO2',
     [only_ways(['normal']), extra_files(['UnpackEqRetained.hs'])],
     multimod_compile, ['UnpackEqRetained', '-v0 -O2 -dcore-lint'])
test('DependentNestedPolyRetainedCall', [only_ways(['normal'])], compile, ['-O2 -dcore-lint'])
test('DependentNegZeroLiterals', [only_ways(['normal'])], compile, ['-O2 -dcore-lint'])
test('HomEqUnliftedKindDeferred', [only_ways(['normal'])], compile,
     ['-fdefer-type-errors -Wno-deferred-type-errors -dcore-lint'])
test('VisibleClassVarsGndClient',
     [extra_files(['../should_run/VisibleClassVariablesProvider.hs'])],
     multimod_compile, ['VisibleClassVarsGndClient', '-v0 -dcore-lint'])
test('VisibleClassVarsBootOk',
     [extra_files(['VisibleClassVarsBootOk.hs', 'VisibleClassVarsBootOk.hs-boot', 'VisibleClassVarsBootOk_aux.hs'])],
     multimod_compile, ['VisibleClassVarsBootOk_aux.hs', '-v0 -dcore-lint'])
test('BareTopLevelConstant', [only_ways(['normal'])], compile, ['-O2 -dcore-lint'])
test('BareTopLevelConstantImported',
     [only_ways(['normal']), extra_files(['BareTopLevelConstantImportedDef.hs'])],
     multimod_compile, ['BareTopLevelConstantImported', '-v0 -O2 -dcore-lint'])
test('OpenTypeEvalO0',
     [only_ways(['normal']), extra_files(['OpenTypeEvalO0Def.hs'])],
     multimod_compile, ['OpenTypeEvalO0', '-v0 -O0 -dcore-lint'])
test('CharTableCompact',
     [only_ways(['normal']), extra_files(['CharTableCompactDef.hs'])],
     multimod_compile, ['CharTableCompact', '-v0 -O0 -dcore-lint'])
test('VerifiedUserRulesLocal', [only_ways(['normal'])], compile, ['-O2 -dcore-lint'])
test('VerifiedUserRulesImported',
     [only_ways(['normal']), extra_files(['VerifiedUserRulesImportedDef.hs'])],
     multimod_compile, ['VerifiedUserRulesImported', '-v0 -O2 -dcore-lint'])
test('SpecConstrGadtCoercionLint', normal, compile, ['-O2 -dcore-lint -dstg-lint'])
test('TotalityProofErasureStg',
     [only_ways(['normal']),
      grep_errmsg(r'(case TotalityProofErasureStg\.(plusZeroR|partialProof|termProof))', [1])],
     compile,
     ['-O2 -dcore-lint -dstg-lint -dcmm-lint -ddump-stg-final -dsuppress-uniques -dno-typeable-binds'])
test('TotalityBaseVerdicts', [only_ways(['normal'])], compile, ['-O0 -fno-code -Werror=non-total'])
test('BuildCoercionExistsOpt', [only_ways(['normal'])], compile, ['-O1 -dcore-lint'])
test('NativeNestedPartialSynonymCoercion', normal, compile, ['-XGHC2024 -Werror -dcore-lint -dstg-lint -fwrite-totality'])
test('RetainedFieldHetEq', [only_ways(['normal'])], compile, ['-dcore-lint'])
test('RetainedExistentialRejig', [only_ways(['normal'])], compile, ['-O1 -dcore-lint'])
test('SpecConstrUnliftedTermVarCo', [only_ways(['normal'])], compile, ['-O2 -dcore-lint -dstg-lint'])
test('StrictRetainedRecordCaseFallback', [only_ways(['normal'])], compile, ['-O2 -dcore-lint -Werror=incomplete-patterns'])
test('UserConjunctionTyFamAmbiguity', [only_ways(['normal'])], compile, ['-O0 -dcore-lint'])
test('SimplClonedRetainedAltUnfolding', [only_ways(['normal'])], compile, ['-O2 -dcore-lint -dstg-lint'])
test('RetainedReqForallConWrapper', [only_ways(['normal'])], compile, ['-O2 -dcore-lint'])
test('FloatInDepBinderAndScrut', [only_ways(['normal'])], compile, ['-O2 -dcore-lint -dstg-lint'])
test('ArityLinearDepFunEta', [only_ways(['normal'])], compile, ['-O2 -dcore-lint -dstg-lint'])
test('TidyDepFunMult',
     [only_ways(['normal']), extra_files(['TidyDepFunMultProv.hs'])],
     multimod_compile, ['TidyDepFunMult', '-v0 -O1 -dcore-lint'])
test('RetainedHieScope', [only_ways(['normal'])], compile, ['-fno-code -fwrite-ide-info -fvalidate-ide-info'])
test('BareConstantRetainedPoly', [only_ways(['normal'])], compile, ['-O0 -dcore-lint'])
test('NestedDepFunRetainedCall', [only_ways(['normal'])], compile, ['-O1 -dcore-lint'])
test('VisibleClassVarsWildcards', normal, compile, ['-dcore-lint'])
test('NativeExtAliasExistentialBundle', normal, compile, ['-dcore-lint'])
test('NativeExtAliasExtendedLetBundle', normal, compile, ['-dcore-lint'])
test('IndexedCaseGlobalCafProof',
     [only_ways(['normal']), extra_files(['IndexedCaseGlobalCafProofProv.hs'])],
     multimod_compile, ['IndexedCaseGlobalCafProof', '-v0 -O2 -dcore-lint -dstg-lint'])
test('RetainedArgFamCastZonk', [only_ways(['normal'])], compile, ['-O0 -dcore-lint'])
test('TotalityIntEqOrd', [only_ways(['normal'])], compile, ['-O0 -fno-code -Werror=non-total'])
test('TotalityMutualStructuralFastPath', [only_ways(['normal'])], compile, ['-O0 -fno-code -Werror=non-total'])
test('TotalityMutualEqDagFastPath', [only_ways(['normal'])], compile, ['-O0 -fno-code -Werror=non-total'])
test('TotalityAbsBindsJoin', [only_ways(['normal'])], compile, ['-O0 -fno-code -Werror=non-total'])
test('TotalityParametricCallbacks', [only_ways(['normal'])], compile, ['-O0 -fno-code -Werror=non-total'])
test('LooseTypeMapCastKey', [only_ways(['normal'])], compile, ['-O0 -dcore-lint -fno-zap-coercions'])
test('CseListLitFinalCore', [only_ways(['normal'])], compile, ['-O2'])

# Compile the provider and the consumer in separate one-shot invocations.
test('NativePromotedSugarOpen',
     [only_ways(['normal']), extra_files(['NativePromotedSugarOperator.hs'])],
     multi_compile,
     [None, [('NativePromotedSugarOperator.hs', '')],
      '-O0 -dcore-lint -fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeAppliedLambdaBinderKind', [only_ways(['normal'])], compile, ['-dcore-lint'])
test('NativePromotedSugarQuote',
     [req_th, req_interp, req_rts_linker, only_ways(['normal'])],
     compile, ['-O0 -dcore-lint ' + config.ghc_th_way_flags])
test('NativePromotedSugarNoDataKinds',
     [only_ways(['normal']), grep_errmsg(r'^(type Chosen .* = if .*)$', [1])],
     compile, ['-ddump-parsed'])

test('NativePromotedListSugarQuote',
     [req_th, req_interp, req_rts_linker, only_ways(['normal'])],
     compile, ['-O0 -dcore-lint ' + config.ghc_th_way_flags])
test('NativePromotedListSugarCallback', [only_ways(['normal'])], compile,
     ['-O0 -dcore-lint'])
test('NativePromotedNestedComprehension', [only_ways(['normal'])], compile,
     ['-O0 -dcore-lint'])
test('NativeMillerCapturedEta', normal, compile, ['-dcore-lint'])
test('O0DepDropUnfoldings', [only_ways(['normal']), extra_files(['O0DepDropUnfoldings.hs'])], makefile_test, ['O0DepDropUnfoldings'])
optimized_equations_files = ['OptimizedSourceEqProvider.hs', 'OptimizedSourceEquations.hs']
test('OptimizedSourceEquationsO0',
     [only_ways(['normal']), extra_files(optimized_equations_files)],
     makefile_test, ['OptimizedSourceEquationsO0'])
test('OptimizedSourceEquationsO2',
     [only_ways(['normal']), extra_files(optimized_equations_files)],
     makefile_test, ['OptimizedSourceEquationsO2'])
test('OptimizedSourceEquationsRule',
     [only_ways(['normal']), extra_files(optimized_equations_files)],
     makefile_test, ['OptimizedSourceEquationsRule'])
test('CorePrepCallIndexDefaultO0',
     [only_ways(['normal']), extra_files(['CorePrepCallIndexDefaultLib.hs', 'CorePrepCallIndexDefault.hs'])],
     multimod_compile, ['CorePrepCallIndexDefault', '-v0 -O0 -dcore-lint'])
test('CorePrepCallIndexDefaultO1',
     [only_ways(['normal']), extra_files(['CorePrepCallIndexDefaultLib.hs', 'CorePrepCallIndexDefault.hs'])],
     multimod_compile, ['CorePrepCallIndexDefault', '-v0 -O1 -dcore-lint'])
test('CorePrepCallIndexDefaultO2',
     [only_ways(['normal']), extra_files(['CorePrepCallIndexDefaultLib.hs', 'CorePrepCallIndexDefault.hs'])],
     multimod_compile, ['CorePrepCallIndexDefault', '-v0 -O2 -dcore-lint -dstg-lint'])

test('TypeLambdaExpectedDependentKind', normal, compile, ['-dcore-lint -dstg-lint'])

test('OpenRegisteredNumerals', normal, compile, [''])
test('LocalOrdDefaults', normal, compile, ['-dcore-lint -dstg-lint'])
test('PolyForEachFunctionInst',
     [only_ways(['normal']), extra_files(['PolyForEachFunctionInstLib.hs'])],
     multimod_compile, ['PolyForEachFunctionInst', '-v0 -O0 -dcore-lint -dstg-lint'])
test('PolyForEachFunctionInstO2',
     [only_ways(['normal']), extra_files(['PolyForEachFunctionInstLib.hs', 'PolyForEachFunctionInst.hs'])],
     multimod_compile, ['PolyForEachFunctionInst', '-v0 -O2 -dcore-lint -dstg-lint'])
test('ClosedEvalNestedNumeral',
     [only_ways(['normal']), extra_files(['ClosedEvalNestedNumeralProvider.hs'])],
     multimod_compile, ['ClosedEvalNestedNumeral', '-v0 -O0 -dcore-lint -dstg-lint'])
test('ClosedEvalNestedNumeralO2',
     [only_ways(['normal']), extra_files(['ClosedEvalNestedNumeralProvider.hs', 'ClosedEvalNestedNumeral.hs'])],
     multimod_compile, ['ClosedEvalNestedNumeral', '-v0 -O2 -dcore-lint -dstg-lint'])
test('NativeRetainedFullLaziness', normal, compile, ['-O2 -dcore-lint -dstg-lint'])
test('UninterpTablePreInline', normal, compile, ['-O2 -dcore-lint -dstg-lint'])
test('SpecConstrDepRuleMatch', normal, compile, ['-O2 -dcore-lint -dstg-lint'])
test('CoinductiveStrictDataLazy', normal, compile, ['-dcore-lint -dstg-lint -Werror=non-total'])
test('CoinductiveIfaceClient',
     [only_ways(['normal']), extra_files(['CoinductiveIfaceProvider.hs'])],
     multimod_compile, ['CoinductiveIfaceClient', '-v0 -dcore-lint -dstg-lint -Werror=non-total'])
test('CoinductiveBoot',
     [only_ways(['normal']), extra_files(['CoinductiveBoot.hs-boot', 'CoinductiveBootUse.hs'])],
     multimod_compile, ['CoinductiveBoot', '-v0 -dcore-lint -dstg-lint'])

test('SizedBisim', [only_ways(['normal'])], compile,
     ['-O0 -dcore-lint -dstg-lint -dcmm-lint -Werror=non-total -package ghc-experimental'])
test('SizedBisimO2',
     [only_ways(['normal']), extra_files(['SizedBisim.hs'])],
     multimod_compile,
     ['SizedBisim', '-v0 -O2 -dcore-lint -dstg-lint -dcmm-lint -Werror=non-total -package ghc-experimental'])
test('SizedIfaceClient',
     [only_ways(['normal']), extra_files(['SizedIfaceProvider.hs'])],
     multimod_compile,
     ['SizedIfaceClient', '-v0 -O0 -dcore-lint -dstg-lint -dcmm-lint -Werror=non-total -Werror=incomplete-patterns -package ghc-experimental'])
test('SizedIfaceClientO2',
     [only_ways(['normal']), extra_files(['SizedIfaceProvider.hs', 'SizedIfaceClient.hs'])],
     multimod_compile,
     ['SizedIfaceClient', '-v0 -O2 -dcore-lint -dstg-lint -dcmm-lint -Werror=non-total -Werror=incomplete-patterns -package ghc-experimental'])
test('SizedDelaySub', [only_ways(['normal'])], compile,
     ['-O0 -dcore-lint -dstg-lint -dcmm-lint -package ghc-experimental'])
test('SizedDelaySubO2',
     [only_ways(['normal']), extra_files(['SizedDelaySub.hs'])],
     multimod_compile,
     ['SizedDelaySub', '-v0 -O2 -dcore-lint -dstg-lint -dcmm-lint -package ghc-experimental'])
test('SizedExtIfaceClient',
     [only_ways(['normal']), extra_files(['SizedExtIfaceProvider.hs'])],
     multimod_compile,
     ['SizedExtIfaceClient', '-v0 -O0 -dcore-lint -dstg-lint -dcmm-lint -Werror=non-total -Werror=incomplete-patterns -package ghc-experimental'])
test('SizedExtIfaceClientO2',
     [only_ways(['normal']), extra_files(['SizedExtIfaceProvider.hs', 'SizedExtIfaceClient.hs'])],
     multimod_compile,
     ['SizedExtIfaceClient', '-v0 -O2 -dcore-lint -dstg-lint -dcmm-lint -Werror=non-total -Werror=incomplete-patterns -package ghc-experimental'])
test('RetainedFieldTable',
     [extra_files(['RetainedFieldTableLib.hs'])],
     multimod_compile, ['RetainedFieldTable', '-v0 -O0 -dcore-lint'])
test('RetainedFieldTableO1',
     [only_ways(['normal']), extra_files(['RetainedFieldTableLib.hs', 'RetainedFieldTable.hs'])],
     multimod_compile, ['RetainedFieldTable', '-v0 -O1 -dcore-lint'])
test('RetainedFieldTableO2',
     [only_ways(['normal']), extra_files(['RetainedFieldTableLib.hs', 'RetainedFieldTable.hs'])],
     multimod_compile, ['RetainedFieldTable', '-v0 -O2 -dcore-lint'])
test('RetainedLargeElim',
     [extra_files(['RetainedLargeElimLib.hs'])],
     multimod_compile, ['RetainedLargeElim', '-v0 -O0 -dcore-lint'])
test('RetainedLargeElimO1',
     [only_ways(['normal']), extra_files(['RetainedLargeElimLib.hs', 'RetainedLargeElim.hs'])],
     multimod_compile, ['RetainedLargeElim', '-v0 -O1 -dcore-lint'])
test('RetainedLargeElimO2',
     [only_ways(['normal']), extra_files(['RetainedLargeElimLib.hs', 'RetainedLargeElim.hs'])],
     multimod_compile, ['RetainedLargeElim', '-v0 -O2 -dcore-lint'])
test('MethodLargeElim', normal, compile, ['-dcore-lint'])
test('MethodLargeElimPoly',
     [extra_files(['MethodLargeElimPolyLib.hs'])],
     multimod_compile, ['MethodLargeElimPoly', '-v0 -dcore-lint -dstg-lint'])
test('MethodLargeElimImport',
     extra_files(['MethodLargeElimLib.hs']),
     multimod_compile, ['MethodLargeElimImport', '-v0 -O1 -dcore-lint'])
test('LargeElimColumns', normal, compile, ['-dcore-lint'])
test('LargeElimColumnsRec', normal, compile, ['-dcore-lint -dstg-lint'])
test('LargeElimColumnsStrict', normal, compile, ['-dcore-lint -dstg-lint'])
test('LargeElimColumnsAbsurd', normal, compile, ['-dcore-lint -dstg-lint'])
test('LargeElimLocals', normal, compile, ['-dcore-lint'])
test('LargeElimLocalsTerm', normal, compile, ['-dcore-lint'])
test('LargeElimLocalsRec', normal, compile, ['-dcore-lint -dstg-lint'])
test('IndexedLargeElimGadt', normal, compile, ['-dcore-lint'])
test('IndexedLargeElimExist', normal, compile, ['-dcore-lint'])
test('IndexedLargeElimDomain', normal, compile, ['-dcore-lint -Wno-inaccessible-code -Wno-overlapping-patterns'])
test('IndexedLargeElimRec', normal, compile, ['-dcore-lint -Werror=non-total'])
test('IndexedLargeElimCatchAll', normal, compile, ['-dcore-lint'])
test('IndexedLargeElimKind', normal, compile, ['-dcore-lint'])
test('IndexedLargeElimSibling', normal, compile, ['-dcore-lint -Wno-inaccessible-code -Wno-overlapping-patterns'])
test('IndexedLargeElimFixedField', normal, compile, ['-dcore-lint'])
test('StrictFieldLargeElim', normal, compile, ['-dcore-lint'])
test('StrictFieldTermTable',
     [extra_files(['StrictFieldTermTableLib.hs'])],
     multimod_compile, ['StrictFieldTermTable', '-v0 -dcore-lint'])
test('StrictFieldDagLargeElim', compile_timeout_multiplier(0.1), compile, [''])
test('StrictDomainDagLargeElim', compile_timeout_multiplier(0.1), compile, [''])
test('IndexedLargeElimRetained', normal, compile, ['-dcore-lint'])
test('RetainedConMatchabilityKind', normal, compile, ['-dcore-lint'])
test('DatatypeKindMatchability', normal, compile, ['-dcore-lint'])
test('DataFamLargeElim',
     [extra_files(['DataFamLargeElimLib.hs'])],
     multimod_compile, ['DataFamLargeElim', '-v0 -dcore-lint'])
test('DataFamTermTable',
     [extra_files(['DataFamTermTableLib.hs'])],
     multimod_compile, ['DataFamTermTable', '-v0 -dcore-lint -dstg-lint'])
test('DataFamTermTableO2',
     [only_ways(['normal']), extra_files(['DataFamTermTableLib.hs', 'DataFamTermTable.hs'])],
     multimod_compile, ['DataFamTermTable', '-v0 -O2 -dcore-lint -dstg-lint'])
test('DataFamTermTableImportedInstance',
     [extra_files(['DataFamTermTableLib.hs'])],
     multimod_compile, ['DataFamTermTableImportedInstance', '-v0 -dcore-lint -dstg-lint'])
test('DataFamTermTableLocal', normal, compile, ['-dcore-lint -dstg-lint'])
test('DataFamTermTableStockDeriving', normal, compile, ['-dcore-lint -dstg-lint'])
test('DataFamTermTableStandaloneStock', normal, compile, ['-dcore-lint -dstg-lint'])
test('DataFamLargeElimLocal', normal, compile, ['-dcore-lint'])
test('DataFamLargeElimHead',
     [extra_files(['DataFamLargeElimHeadLib.hs'])],
     multimod_compile, ['DataFamLargeElimHead', '-v0 -dcore-lint'])
test('IndexedLargeElim',
     [extra_files(['IndexedLargeElimLib.hs'])],
     multimod_compile, ['IndexedLargeElim', '-v0 -O0 -dcore-lint'])
test('IndexedLargeElimO1',
     [only_ways(['normal']), extra_files(['IndexedLargeElimLib.hs', 'IndexedLargeElim.hs'])],
     multimod_compile, ['IndexedLargeElim', '-v0 -O1 -dcore-lint'])
test('IndexedLargeElimO2',
     [only_ways(['normal']), extra_files(['IndexedLargeElimLib.hs', 'IndexedLargeElim.hs'])],
     multimod_compile, ['IndexedLargeElim', '-v0 -O2 -dcore-lint'])
test('RetainedConResult',
     [extra_files(['RetainedConResultLib.hs'])],
     multimod_compile, ['RetainedConResult', '-v0 -O0 -dcore-lint'])
test('RetainedConResultO1',
     [only_ways(['normal']), extra_files(['RetainedConResultLib.hs', 'RetainedConResult.hs'])],
     multimod_compile, ['RetainedConResult', '-v0 -O1 -dcore-lint'])
test('RetainedConResultO2',
     [only_ways(['normal']), extra_files(['RetainedConResultLib.hs', 'RetainedConResult.hs'])],
     multimod_compile, ['RetainedConResult', '-v0 -O2 -dcore-lint'])
test('RetainedCaseRefine',
     [extra_files(['RetainedFieldTableLib.hs'])],
     multimod_compile, ['RetainedCaseRefine', '-v0 -O0 -dcore-lint'])
test('RetainedCaseRefineO1',
     [only_ways(['normal']), extra_files(['RetainedFieldTableLib.hs', 'RetainedCaseRefine.hs'])],
     multimod_compile, ['RetainedCaseRefine', '-v0 -O1 -dcore-lint'])
test('RetainedCaseRefineO2',
     [only_ways(['normal']), extra_files(['RetainedFieldTableLib.hs', 'RetainedCaseRefine.hs'])],
     multimod_compile, ['RetainedCaseRefine', '-v0 -O2 -dcore-lint'])
test('RetainedRefineTotal', normal, compile, ['-dcore-lint -Werror=non-total'])
test('CaseBranchTypeAnn',
     [extra_files(['RetainedFieldTableLib.hs'])],
     multimod_compile, ['CaseBranchTypeAnn', '-v0 -O0 -dcore-lint'])
test('CaseBranchTypeAnnO2',
     [only_ways(['normal']), extra_files(['RetainedFieldTableLib.hs', 'CaseBranchTypeAnn.hs'])],
     multimod_compile, ['CaseBranchTypeAnn', '-v0 -O2 -dcore-lint'])
test('RetainedConArg',
     [extra_files(['RetainedFieldTableLib.hs', 'RetainedCaseRefine.hs'])],
     multimod_compile, ['RetainedConArg', '-v0 -O0 -dcore-lint -dstg-lint'])
test('RetainedConArgO2',
     [only_ways(['normal']),
      extra_files(['RetainedFieldTableLib.hs', 'RetainedCaseRefine.hs', 'RetainedConArg.hs'])],
     multimod_compile, ['RetainedConArg', '-v0 -O2 -dcore-lint -dstg-lint'])
test('IndexedFloatedConstant',
     [only_ways(['normal']), extra_files(['IndexedFloatedConstant.hs'])],
     makefile_test, ['IndexedFloatedConstant'])
test('IndexedInlinedHelperO1',
     [only_ways(['normal']), extra_files(['IndexedInlinedHelperLib.hs', 'IndexedInlinedHelper.hs'])],
     multimod_compile, ['IndexedInlinedHelper', '-v0 -O1 -dcore-lint'])
test('IndexedInlinedHelperO2',
     [only_ways(['normal']), extra_files(['IndexedInlinedHelperLib.hs', 'IndexedInlinedHelper.hs'])],
     multimod_compile, ['IndexedInlinedHelper', '-v0 -O2 -dcore-lint'])
test('GadtFixedIndexTable',
     [extra_files(['GadtFixedIndexTableLib.hs'])],
     multimod_compile, ['GadtFixedIndexTable', '-v0 -O0 -dcore-lint'])
test('GadtFixedIndexTableO1',
     [only_ways(['normal']), extra_files(['GadtFixedIndexTableLib.hs', 'GadtFixedIndexTable.hs'])],
     multimod_compile, ['GadtFixedIndexTable', '-v0 -O1 -dcore-lint'])
test('GadtFixedIndexTableO2',
     [only_ways(['normal']), extra_files(['GadtFixedIndexTableLib.hs', 'GadtFixedIndexTable.hs'])],
     multimod_compile, ['GadtFixedIndexTable', '-v0 -O2 -dcore-lint'])
test('RetainedResultIndex',
     [extra_files(['RetainedResultIndexLib.hs'])],
     multimod_compile, ['RetainedResultIndex', '-v0 -O0 -dcore-lint'])
test('RetainedResultIndexO1',
     [only_ways(['normal']), extra_files(['RetainedResultIndexLib.hs', 'RetainedResultIndex.hs'])],
     multimod_compile, ['RetainedResultIndex', '-v0 -O1 -dcore-lint'])
test('RetainedResultIndexO2',
     [only_ways(['normal']), extra_files(['RetainedResultIndexLib.hs', 'RetainedResultIndex.hs'])],
     multimod_compile, ['RetainedResultIndex', '-v0 -O2 -dcore-lint'])
test('ForeachResultIndexTable',
     [extra_files(['ForeachResultIndexTableLib.hs'])],
     multimod_compile, ['ForeachResultIndexTable', '-v0 -O0 -dcore-lint'])
test('ForeachResultIndexTableO1',
     [only_ways(['normal']), extra_files(['ForeachResultIndexTableLib.hs', 'ForeachResultIndexTable.hs'])],
     multimod_compile, ['ForeachResultIndexTable', '-v0 -O1 -dcore-lint'])
test('ForeachResultIndexTableO2',
     [only_ways(['normal']), extra_files(['ForeachResultIndexTableLib.hs', 'ForeachResultIndexTable.hs'])],
     multimod_compile, ['ForeachResultIndexTable', '-v0 -O2 -dcore-lint'])
test('ForeachEarlyTable',
     normal,
     compile, ['-v0 -O0 -dcore-lint'])
test('ForeachEarlyTableO1',
     [only_ways(['normal']), extra_files(['ForeachEarlyTable.hs'])],
     multimod_compile, ['ForeachEarlyTable', '-v0 -O1 -dcore-lint'])
test('ForeachEarlyTableO2',
     [only_ways(['normal']), extra_files(['ForeachEarlyTable.hs'])],
     multimod_compile, ['ForeachEarlyTable', '-v0 -O2 -dcore-lint'])
test('ForeachEarlyTableOpaque',
     normal,
     compile, ['-v0 -O0 -dcore-lint'])
test('ForeachEarlyTableOpaqueO1',
     [only_ways(['normal']), extra_files(['ForeachEarlyTableOpaque.hs'])],
     multimod_compile, ['ForeachEarlyTableOpaque', '-v0 -O1 -dcore-lint'])
test('ForeachEarlyTableOpaqueO2',
     [only_ways(['normal']), extra_files(['ForeachEarlyTableOpaque.hs'])],
     multimod_compile, ['ForeachEarlyTableOpaque', '-v0 -O2 -dcore-lint'])
test('ForeachEarlyTableLocalFamInst',
     [extra_files(['ForeachEarlyTableLocalFamInstLib.hs'])],
     multimod_compile, ['ForeachEarlyTableLocalFamInst', '-v0 -O0 -dcore-lint'])
test('ForeachTypeKindGate',
     normal,
     compile, ['-v0 -O0 -dcore-lint'])
test('ForeachSynKindTable',
     [extra_files(['ForeachSynKindTableLib.hs'])],
     multimod_compile, ['ForeachSynKindTable', '-v0 -O0 -dcore-lint'])
test('OrdinaryCallerTable',
     [extra_files(['OrdinaryCallerTableLib.hs'])],
     multimod_compile, ['OrdinaryCallerTable', '-v0 -O0 -dcore-lint'])
test('OrdinaryCallerTableO1',
     [only_ways(['normal']), extra_files(['OrdinaryCallerTableLib.hs', 'OrdinaryCallerTable.hs'])],
     multimod_compile, ['OrdinaryCallerTable', '-v0 -O1 -dcore-lint'])
test('OrdinaryCallerTableO2',
     [only_ways(['normal']), extra_files(['OrdinaryCallerTableLib.hs', 'OrdinaryCallerTable.hs'])],
     multimod_compile, ['OrdinaryCallerTable', '-v0 -O2 -dcore-lint'])
test('DesugaredRowsTable',
     [extra_files(['DesugaredRowsTableBase.hs', 'DesugaredRowsTableLib.hs'])],
     multimod_compile, ['DesugaredRowsTable', '-v0 -O0 -dcore-lint'])
test('DesugaredRowsTableO1',
     [only_ways(['normal']), extra_files(['DesugaredRowsTableBase.hs', 'DesugaredRowsTableLib.hs', 'DesugaredRowsTable.hs'])],
     multimod_compile, ['DesugaredRowsTable', '-v0 -O1 -dcore-lint'])
test('DesugaredRowsTableO2',
     [only_ways(['normal']), extra_files(['DesugaredRowsTableBase.hs', 'DesugaredRowsTableLib.hs', 'DesugaredRowsTable.hs'])],
     multimod_compile, ['DesugaredRowsTable', '-v0 -O2 -dcore-lint'])
test('DesugaredRowsNested',
     [extra_files(['DesugaredRowsNestedLib.hs'])],
     multimod_compile, ['DesugaredRowsNested', '-v0 -O0 -dcore-lint'])
test('DesugaredRowsNestedO1',
     [only_ways(['normal']), extra_files(['DesugaredRowsNestedLib.hs', 'DesugaredRowsNested.hs'])],
     multimod_compile, ['DesugaredRowsNested', '-v0 -O1 -dcore-lint'])
test('DesugaredRowsNestedO2',
     [only_ways(['normal']), extra_files(['DesugaredRowsNestedLib.hs', 'DesugaredRowsNested.hs'])],
     multimod_compile, ['DesugaredRowsNested', '-v0 -O2 -dcore-lint'])
test('DesugaredRowsCse',
     [extra_files(['DesugaredRowsCseLib.hs'])],
     multimod_compile, ['DesugaredRowsCse', '-v0 -O0 -dcore-lint'])
test('DesugaredRowsCseO1',
     [only_ways(['normal']), extra_files(['DesugaredRowsCseLib.hs', 'DesugaredRowsCse.hs'])],
     multimod_compile, ['DesugaredRowsCse', '-v0 -O1 -dcore-lint'])
test('DesugaredRowsCseO2',
     [only_ways(['normal']), extra_files(['DesugaredRowsCseLib.hs', 'DesugaredRowsCse.hs'])],
     multimod_compile, ['DesugaredRowsCse', '-v0 -O2 -dcore-lint'])
test('RetainedSortPick',
     [extra_files(['RetainedSortPickLib.hs'])],
     multimod_compile, ['RetainedSortPick', '-v0 -O0 -dcore-lint'])
test('RetainedSortPickO1',
     [only_ways(['normal']), extra_files(['RetainedSortPickLib.hs', 'RetainedSortPick.hs'])],
     multimod_compile, ['RetainedSortPick', '-v0 -O1 -dcore-lint'])
test('RetainedSortPickO2',
     [only_ways(['normal']), extra_files(['RetainedSortPickLib.hs', 'RetainedSortPick.hs'])],
     multimod_compile, ['RetainedSortPick', '-v0 -O2 -dcore-lint'])
test('PromotedConEqBinder', normal, compile, ['-dcore-lint'])
test('PromotedConEqBinderXM',
     [only_ways(['normal']),
      extra_files(['PromotedConEqBinderLib.hs', 'PromotedConEqBinderClient.hs'])],
     multimod_compile, ['PromotedConEqBinderClient', '-v0 -dcore-lint'])
test('RetainedTeleProofTable',
     [extra_files(['RetainedTeleProofTableLib.hs'])],
     multimod_compile, ['RetainedTeleProofTable', '-v0 -O0 -dcore-lint'])
test('RetainedTeleProofTableO1',
     [only_ways(['normal']), extra_files(['RetainedTeleProofTableLib.hs', 'RetainedTeleProofTable.hs'])],
     multimod_compile, ['RetainedTeleProofTable', '-v0 -O1 -dcore-lint'])
test('RetainedTeleProofTableO2',
     [only_ways(['normal']), extra_files(['RetainedTeleProofTableLib.hs', 'RetainedTeleProofTable.hs'])],
     multimod_compile, ['RetainedTeleProofTable', '-v0 -O2 -dcore-lint'])
test('RetainedTeleZappedTable',
     [extra_files(['RetainedTeleZappedTableLib.hs'])],
     multimod_compile, ['RetainedTeleZappedTable', '-v0 -O0 -dcore-lint'])
test('RetainedTeleZappedTableO1',
     [only_ways(['normal']), extra_files(['RetainedTeleZappedTableLib.hs', 'RetainedTeleZappedTable.hs'])],
     multimod_compile, ['RetainedTeleZappedTable', '-v0 -O1 -dcore-lint'])
test('RetainedTeleZappedTableO2',
     [only_ways(['normal']), extra_files(['RetainedTeleZappedTableLib.hs', 'RetainedTeleZappedTable.hs'])],
     multimod_compile, ['RetainedTeleZappedTable', '-v0 -O2 -dcore-lint'])
test('RetainedSortedDesc',
     [extra_files(['RetainedSortedDescLib.hs'])],
     multimod_compile, ['RetainedSortedDesc', '-v0 -O0 -dcore-lint'])
test('RetainedSortedDescO1',
     [only_ways(['normal']), extra_files(['RetainedSortedDescLib.hs', 'RetainedSortedDesc.hs'])],
     multimod_compile, ['RetainedSortedDesc', '-v0 -O1 -dcore-lint'])
test('RetainedSortedDescO2',
     [only_ways(['normal']), extra_files(['RetainedSortedDescLib.hs', 'RetainedSortedDesc.hs'])],
     multimod_compile, ['RetainedSortedDesc', '-v0 -O2 -dcore-lint'])
test('RetainedSortedResultDesc',
     [extra_files(['RetainedSortedResultDescLib.hs'])],
     multimod_compile, ['RetainedSortedResultDesc', '-v0 -O0 -dcore-lint'])
test('RetainedSortedResultDescO1',
     [only_ways(['normal']), extra_files(['RetainedSortedResultDescLib.hs', 'RetainedSortedResultDesc.hs'])],
     multimod_compile, ['RetainedSortedResultDesc', '-v0 -O1 -dcore-lint'])
test('RetainedSortedResultDescO2',
     [only_ways(['normal']), extra_files(['RetainedSortedResultDescLib.hs', 'RetainedSortedResultDesc.hs'])],
     multimod_compile, ['RetainedSortedResultDesc', '-v0 -O2 -dcore-lint'])
test('RetainedSortedResultDescEarly', normal, compile, ['-O0 -dcore-lint'])
test('RetainedSortedResultDescEarlyO1',
     [only_ways(['normal']), extra_files(['RetainedSortedResultDescEarly.hs'])],
     multimod_compile, ['RetainedSortedResultDescEarly', '-v0 -O1 -dcore-lint'])
test('NativeLinearConUnfoldingO1',
     [only_ways(['normal']), extra_files(['NativeLinearConUnfoldingLib.hs', 'NativeLinearConUnfolding.hs'])],
     multimod_compile, ['NativeLinearConUnfolding', '-v0 -O1 -dcore-lint'])
test('NativeLinearConUnfoldingO2',
     [only_ways(['normal']), extra_files(['NativeLinearConUnfoldingLib.hs', 'NativeLinearConUnfolding.hs'])],
     multimod_compile, ['NativeLinearConUnfolding', '-v0 -O2 -dcore-lint'])
test('PromotedConFieldForget', normal, compile, ['-O1 -dcore-lint'])
test('EtaForgetCrossModule',
     [only_ways(['normal']),
      extra_files(['EtaForgetBase.hs', 'EtaForgetA.hs', 'EtaForgetB.hs', 'EtaForgetCrossModule.hs'])],
     multimod_compile, ['EtaForgetCrossModule', '-v0 -O1 -dcore-lint'])
test('EtaForgetMixed',
     [only_ways(['normal']),
      extra_files(['EtaForgetBase.hs', 'EtaForgetA.hs', 'EtaForgetLambda.hs', 'EtaForgetMixed.hs'])],
     multimod_compile, ['EtaForgetMixed', '-v0 -O1 -dcore-lint'])
test('NamedOpaqueIndexNormalise',
     [only_ways(['normal']),
      extra_files(['NamedOpaqueIndexNormaliseLib.hs', 'NamedOpaqueIndexNormalise.hs'])],
     multimod_compile, ['NamedOpaqueIndexNormalise', '-v0 -O1 -dcore-lint'])
test('NamedOpaqueIndexBinderSwap',
     [only_ways(['normal']),
      extra_files(['NamedOpaqueIndexAliasLib.hs', 'NamedOpaqueIndexBinderSwap.hs'])],
     multimod_compile, ['NamedOpaqueIndexBinderSwap', '-v0 -O1 -dcore-lint'])
test('NamedOpaqueIndexBeta',
     [only_ways(['normal']),
      extra_files(['NamedOpaqueIndexAliasLib.hs', 'NamedOpaqueIndexBeta.hs'])],
     multimod_compile, ['NamedOpaqueIndexBeta', '-v0 -O1 -dcore-lint'])
test('PromotedConFieldPolyFam', normal, compile, ['-dcore-lint'])
test('NaturalSpecialisedCall', normal, compile, ['-dcore-lint'])
test('LocalConstructorFunction', normal, compile, ['-dcore-lint'])
test('DependentSumSites', normal, compile, ['-dcore-lint'])
test('NativeLocalWildcardTypeSynonym', normal, compile, [''])
test('TotalityDerivedEq', normal, compile, ['-O0 -dcore-lint -Werror=non-total'])
test('TotalityEqConstraintRec', normal, compile, ['-O0 -dcore-lint -Werror=non-total'])
test('TotalityGadtRebuild', normal, compile, ['-O0 -dcore-lint -Werror=non-total'])
test('TotalityPrimOps', normal, compile, ['-O0 -dcore-lint -Werror=non-total'])
test('TotalityUnsatisfiable', normal, compile, ['-O0 -dcore-lint -Werror=non-total'])
test('TotalityUnsatisfiableO1',
     [only_ways(['normal']), extra_files(['TotalityUnsatisfiable.hs'])],
     multimod_compile, ['TotalityUnsatisfiable', '-v0 -O1 -dcore-lint -Werror=non-total'])
test('TotalityEmptyFamilyPos',
     [only_ways(['normal']), extra_files(['TotalityEmptyFamilyPosLib.hs', 'TotalityEmptyFamilyPos.hs'])],
     multimod_compile, ['TotalityEmptyFamilyPos', '-v0 -O0 -dcore-lint -Werror=non-total'])
test('TotalityPromotedConPos', normal, compile, ['-O0 -dcore-lint -Werror=non-total'])
test('TotalityForeachCoverage', normal, compile, ['-O0 -dcore-lint -Werror=incomplete-patterns -Werror=non-total'])
test('TotalityForeachCoverageTotalOnly', normal, compile, ['-O0 -dcore-lint -Werror=non-total'])
test('RetainedResultExplicitForall',
     [only_ways(['normal']), extra_files(['RetainedResultExplicitForallLib.hs', 'RetainedResultExplicitForall.hs'])],
     multimod_compile, ['RetainedResultExplicitForall', '-v0 -O0 -dcore-lint'])
test('ReifyDataConForEach',
     [req_th, req_interp, req_rts_linker, only_ways(['normal'])],
     compile, ['-O0 -dcore-lint ' + config.ghc_th_way_flags])
test('UninterpTableIfaceApplyO1',
     [only_ways(['normal']),
      extra_files(['UninterpTableIfaceApplyDefs.hs', 'UninterpTableIfaceApplyMid.hs', 'UninterpTableIfaceApplyClient.hs'])],
     multimod_compile, ['UninterpTableIfaceApplyClient', '-v0 -O1 -dcore-lint -dstg-lint'])
test('UninterpTableIfaceApplyO2',
     [only_ways(['normal']),
      extra_files(['UninterpTableIfaceApplyDefs.hs', 'UninterpTableIfaceApplyMid.hs', 'UninterpTableIfaceApplyClient.hs'])],
     multimod_compile, ['UninterpTableIfaceApplyClient', '-v0 -O2 -dcore-lint -dstg-lint'])
test('UninterpTableIfaceApplyExposeO0',
     [only_ways(['normal']),
      extra_files(['UninterpTableIfaceApplyDefs.hs', 'UninterpTableIfaceApplyMid.hs', 'UninterpTableIfaceApplyClient.hs'])],
     multimod_compile, ['UninterpTableIfaceApplyClient', '-v0 -O0 -fexpose-all-unfoldings -fno-omit-interface-pragmas -dcore-lint -dstg-lint'])
test('RetainedSortedRefine',
     [extra_files(['RetainedSortedRefineLib.hs'])],
     multimod_compile, ['RetainedSortedRefine', '-v0 -O0 -dcore-lint -dstg-lint'])
test('RetainedSortedRefineO2',
     [only_ways(['normal']),
      extra_files(['RetainedSortedRefineLib.hs', 'RetainedSortedRefine.hs'])],
     multimod_compile, ['RetainedSortedRefine', '-v0 -O2 -dcore-lint -dstg-lint'])
test('RetainedSortedRefineTotal',
     [only_ways(['normal']),
      extra_files(['RetainedSortedRefineLib.hs'])],
     multimod_compile, ['RetainedSortedRefineTotal', '-v0 -dcore-lint'])
test('TotalityDictFootprints', [only_ways(['normal'])], compile, ['-O0 -fno-code -Werror=non-total'])
test('TotalityDictFootprintsCrossModO0',
     [only_ways(['normal']), extra_files(['TotalityDictFootprintsProv.hs', 'TotalityDictFootprintsCrossMod.hs'])],
     multimod_compile, ['TotalityDictFootprintsCrossMod', '-v0 -O0 -fwrite-interface -fwrite-totality -Werror=non-total'])
test('TotalityDictFootprintsCrossModO1',
     [only_ways(['normal']), extra_files(['TotalityDictFootprintsProv.hs', 'TotalityDictFootprintsCrossMod.hs'])],
     multimod_compile, ['TotalityDictFootprintsCrossMod', '-v0 -O1 -fwrite-interface -fwrite-totality -Werror=non-total'])
test('UnShUnKleisliEarlyTable',
     [only_ways(['normal']),
      extra_files(['UnShUnKleisliEarlyTableLib.hs', 'UnShUnKleisliEarlyTable.hs'])],
     multimod_compile, ['UnShUnKleisliEarlyTable', '-v0 -dcore-lint'])
test('PairBuilderLet', [only_ways(['normal']), extra_files(['PairBuilderLetLib.hs'])],
     multimod_compile, ['PairBuilderLet', '-v0 -O0 -dcore-lint -dstg-lint'])
test('PairBuilderLetO2',
     [only_ways(['normal']), extra_files(['PairBuilderLetLib.hs', 'PairBuilderLet.hs'])],
     multimod_compile, ['PairBuilderLet', '-v0 -O2 -dcore-lint -dstg-lint'])
test('NonRecGuardSourceTable',
     [only_ways(['normal']),
      extra_files(['NonRecGuardSourceTableLib.hs', 'NonRecGuardSourceTable.hs'])],
     multimod_compile, ['NonRecGuardSourceTable', '-v0 -O0 -dcore-lint'])
test('NonRecGuardSourceTableO1',
     [only_ways(['normal']),
      extra_files(['NonRecGuardSourceTableLib.hs', 'NonRecGuardSourceTable.hs'])],
     multimod_compile, ['NonRecGuardSourceTable', '-v0 -O1 -dcore-lint'])
test('NonRecGuardSourceTableO2',
     [only_ways(['normal']),
      extra_files(['NonRecGuardSourceTableLib.hs', 'NonRecGuardSourceTable.hs'])],
     multimod_compile, ['NonRecGuardSourceTable', '-v0 -O2 -dcore-lint'])
test('CseSourceTableCompareNat',
     [only_ways(['normal']),
      extra_files(['CseSourceTableCompareNatLib.hs', 'CseSourceTableCompareNat.hs'])],
     multimod_compile, ['CseSourceTableCompareNat', '-v0 -O0 -dcore-lint'])
test('CseSourceTableCompareNatO1',
     [only_ways(['normal']),
      extra_files(['CseSourceTableCompareNatLib.hs', 'CseSourceTableCompareNat.hs'])],
     multimod_compile, ['CseSourceTableCompareNat', '-v0 -O1 -dcore-lint'])
test('CseSourceTableCompareNatO2',
     [only_ways(['normal']),
      extra_files(['CseSourceTableCompareNatLib.hs', 'CseSourceTableCompareNat.hs'])],
     multimod_compile, ['CseSourceTableCompareNat', '-v0 -O2 -dcore-lint'])
test('NativeOpenIndexedAppendNoRulesO1',
     [only_ways(['normal']),
      extra_files(['../should_run/PackedVecLibrary.hs', 'NativeOpenIndexedAppendNoRules.hs'])],
     multimod_compile, ['NativeOpenIndexedAppendNoRules', '-v0 -O1 -fenable-rewrite-rules -fwrite-source-equations -dcore-lint'])
test('NativeOpenIndexedAppendNoRulesO2',
     [only_ways(['normal']),
      extra_files(['../should_run/PackedVecLibrary.hs', 'NativeOpenIndexedAppendNoRules.hs'])],
     multimod_compile, ['NativeOpenIndexedAppendNoRules', '-v0 -O2 -fenable-rewrite-rules -fwrite-source-equations -dcore-lint'])
test('RetainedSortedConArg',
     [extra_files(['RetainedSortedRefineLib.hs', 'RetainedSortedRefine.hs'])],
     multimod_compile, ['RetainedSortedConArg', '-v0 -O0 -dcore-lint -dstg-lint'])
test('RetainedSortedConArgO2',
     [only_ways(['normal']),
      extra_files(['RetainedSortedRefineLib.hs', 'RetainedSortedRefine.hs', 'RetainedSortedConArg.hs'])],
     multimod_compile, ['RetainedSortedConArg', '-v0 -O2 -dcore-lint -dstg-lint'])
test('RetainedConGivenEvBind', normal, compile, ['-O0 -dcore-lint -dstg-lint'])
test('RetainedConGivenEvBindO2',
     [only_ways(['normal']), extra_files(['RetainedConGivenEvBind.hs'])],
     multimod_compile, ['RetainedConGivenEvBind', '-v0 -O2 -dcore-lint -dstg-lint'])
test('RetainedSumForeachPayload', normal, compile, ['-O0 -dcore-lint -dstg-lint'])
test('RetainedSumForeachPayloadO2',
     [only_ways(['normal']), extra_files(['RetainedSumForeachPayload.hs'])],
     multimod_compile, ['RetainedSumForeachPayload', '-v0 -O2 -dcore-lint -dstg-lint'])
test('RetainedNestedCastAndPartial', normal, compile, ['-O0 -dcore-lint -dstg-lint'])
test('RetainedNestedCastAndPartialO2',
     [only_ways(['normal']), extra_files(['RetainedNestedCastAndPartial.hs'])],
     multimod_compile, ['RetainedNestedCastAndPartial', '-v0 -O2 -dcore-lint -dstg-lint'])
test('RetainedEquationShapes', normal, compile, ['-O0 -dcore-lint -dstg-lint'])
test('RetainedEquationShapesO2',
     [only_ways(['normal']), extra_files(['RetainedEquationShapes.hs'])],
     multimod_compile, ['RetainedEquationShapes', '-v0 -O2 -dcore-lint -dstg-lint'])
test('RetainedNestedCallCaseGadt', normal, compile, ['-O0 -dcore-lint -dstg-lint'])
test('RetainedNestedCallCaseGadtO2',
     [only_ways(['normal']), extra_files(['RetainedNestedCallCaseGadt.hs'])],
     multimod_compile, ['RetainedNestedCallCaseGadt', '-v0 -O2 -dcore-lint -dstg-lint'])
test('RetainedCallCaseEarlyLookup', normal, compile, ['-O0 -dcore-lint -dstg-lint'])
test('RetainedCallCaseEarlyLookupO2',
     [only_ways(['normal']), extra_files(['RetainedCallCaseEarlyLookup.hs'])],
     multimod_compile, ['RetainedCallCaseEarlyLookup', '-v0 -O2 -dcore-lint -dstg-lint'])
test('RetainedConBeforeVarGadt', normal, compile, ['-O0 -dcore-lint -dstg-lint'])
test('RetainedConBeforeVarGadtO2',
     [only_ways(['normal']), extra_files(['RetainedConBeforeVarGadt.hs'])],
     multimod_compile, ['RetainedConBeforeVarGadt', '-v0 -O2 -dcore-lint -dstg-lint'])
test('HeqIfaceCoreAltType',
     [only_ways(['normal']),
      extra_files(['HeqIfaceCoreAltTypeLib.hs', 'HeqIfaceCoreAltType.hs'])],
     multimod_compile,
     ['HeqIfaceCoreAltType', '-v0 -dcore-lint -dstg-lint'])
test('HeqIfaceCoreAltTypeO2',
     [only_ways(['normal']),
      extra_files(['HeqIfaceCoreAltTypeLib.hs', 'HeqIfaceCoreAltType.hs'])],
     multimod_compile,
     ['HeqIfaceCoreAltType', '-v0 -O2 -dcore-lint -dstg-lint'])
test('PolyGuardSourceTable',
     [only_ways(['normal']),
      extra_files(['PolyGuardSourceTableLib.hs', 'PolyGuardSourceTable.hs'])],
     multimod_compile, ['PolyGuardSourceTable', '-v0 -O0 -dcore-lint -dstg-lint'])
test('PolyGuardSourceTableO2',
     [only_ways(['normal']),
      extra_files(['PolyGuardSourceTableLib.hs', 'PolyGuardSourceTable.hs'])],
     multimod_compile, ['PolyGuardSourceTable', '-v0 -O2 -dcore-lint -dstg-lint'])
test('GadtListLitO1Cert',
     [only_ways(['normal'])],
     compile, ['-O1 -dcore-lint -dstg-lint'])
test('GadtListLitO1CertO2',
     [only_ways(['normal']), extra_files(['GadtListLitO1Cert.hs'])],
     multimod_compile, ['GadtListLitO1Cert', '-v0 -O2 -dcore-lint -dstg-lint'])
test('GadtListLitO1CertLate',
     [only_ways(['normal']),
      extra_files(['GadtListLitO1CertLateLib.hs', 'GadtListLitO1CertLate.hs'])],
     multimod_compile, ['GadtListLitO1CertLate', '-v0 -O1 -dcore-lint -dstg-lint'])
test('GadtListLitO1CertLateO2',
     [only_ways(['normal']),
      extra_files(['GadtListLitO1CertLateLib.hs', 'GadtListLitO1CertLate.hs'])],
     multimod_compile, ['GadtListLitO1CertLate', '-v0 -O2 -dcore-lint -dstg-lint'])
test('NativeLocalListLitRecRules', normal, compile, ['-O1 -fenable-rewrite-rules -dcore-lint -dstg-lint'])
test('NativeLocalListLitRecRulesO2',
     [only_ways(['normal']), extra_files(['NativeLocalListLitRecRules.hs'])],
     multimod_compile, ['NativeLocalListLitRecRules', '-v0 -O2 -fenable-rewrite-rules -dcore-lint -dstg-lint'])
test('PublicTableTransitive',
     [only_ways(['normal']),
      extra_files(['PublicTableTransitiveInternal.hs', 'PublicTableTransitiveMid.hs', 'PublicTableTransitiveWrap.hs', 'PublicTableTransitive.hs'])],
     multimod_compile, ['PublicTableTransitive', '-v0 -O0 -Werror -dcore-lint -dstg-lint'])
test('PublicTableTransitiveO2',
     [only_ways(['normal']),
      extra_files(['PublicTableTransitiveInternal.hs', 'PublicTableTransitiveMid.hs', 'PublicTableTransitiveWrap.hs', 'PublicTableTransitive.hs'])],
     multimod_compile, ['PublicTableTransitive', '-v0 -O2 -Werror -dcore-lint -dstg-lint'])
test('LocalForEachJoinRec', normal, compile, ['-O0 -dcore-lint -dstg-lint'])
test('LocalForEachJoinRecO2',
     [only_ways(['normal']), extra_files(['LocalForEachJoinRec.hs'])],
     multimod_compile, ['LocalForEachJoinRec', '-v0 -O2 -dcore-lint -dstg-lint'])
test('NestedConRetainedArg', normal, compile, ['-O0 -dcore-lint -dstg-lint -dcmm-lint'])
test('NestedConRetainedArgO1',
     [only_ways(['normal']), extra_files(['NestedConRetainedArg.hs'])],
     multimod_compile, ['NestedConRetainedArg', '-v0 -O1 -dcore-lint -dstg-lint -dcmm-lint'])
test('NestedConRetainedArgO2',
     [only_ways(['normal']), extra_files(['NestedConRetainedArg.hs'])],
     multimod_compile, ['NestedConRetainedArg', '-v0 -O2 -dcore-lint -dstg-lint -dcmm-lint'])
test('NestedConRetainedArgNoPre',
     [only_ways(['normal']), extra_files(['NestedConRetainedArg.hs'])],
     multimod_compile, ['NestedConRetainedArg', '-v0 -O1 -fno-pre-inlining -dcore-lint -dstg-lint -dcmm-lint'])
test('RetainedInteriorConstraintMatch', normal, compile, ['-O0 -dcore-lint -dstg-lint'])
test('RetainedInteriorConstraintMatchO2',
     [only_ways(['normal']), extra_files(['RetainedInteriorConstraintMatch.hs'])],
     multimod_compile, ['RetainedInteriorConstraintMatch', '-v0 -O2 -dcore-lint -dstg-lint'])
test('RetainedLeadingReqForAllMatch', normal, compile, ['-O0 -dcore-lint -dstg-lint'])
test('RetainedLeadingReqForAllMatchO2',
     [only_ways(['normal']), extra_files(['RetainedLeadingReqForAllMatch.hs'])],
     multimod_compile, ['RetainedLeadingReqForAllMatch', '-v0 -O2 -dcore-lint -dstg-lint'])
test('RetainedGadtCastConArg', normal, compile, ['-O0 -dcore-lint -dstg-lint'])
test('RetainedGadtCastConArgO2',
     [only_ways(['normal']), extra_files(['RetainedGadtCastConArg.hs'])],
     multimod_compile, ['RetainedGadtCastConArg', '-v0 -O2 -dcore-lint -dstg-lint'])
test('SizedPrimTyLit',
     [extra_files(['SizedPrimTyLitProv.hs'])],
     multimod_compile, ['SizedPrimTyLit', '-v0 -O0 -dcore-lint -dstg-lint -dcmm-lint'])
test('SizedPrimTyLitO2',
     [only_ways(['normal']), extra_files(['SizedPrimTyLitProv.hs', 'SizedPrimTyLit.hs'])],
     multimod_compile, ['SizedPrimTyLit', '-v0 -O2 -dcore-lint -dstg-lint -dcmm-lint'])
test('TotalityTrustedOk',
     [only_ways(['normal']),
      extra_files(['TotalityTrustedProv.hs', 'TotalityTrustedModProv.hs', 'TotalityTrustedModWarnOrder.hs'])],
     multimod_compile, ['TotalityTrustedOk', '-v0 -O0 -dcore-lint -dstg-lint -dcmm-lint -fwrite-interface -fwrite-totality -Werror=non-total'])
test('TotalityTrustedOkO2',
     [only_ways(['normal']),
      extra_files(['TotalityTrustedProv.hs', 'TotalityTrustedModProv.hs', 'TotalityTrustedModWarnOrder.hs',
                   'TotalityTrustedOk.hs'])],
     multimod_compile, ['TotalityTrustedOk', '-v0 -O2 -dcore-lint -dstg-lint -dcmm-lint -fwrite-interface -fwrite-totality -Werror=non-total'])
test('TotalityBootAcyclic',
     [only_ways(['normal']),
      extra_files(['TotalityBootAcyclicB.hs-boot', 'TotalityBootAcyclicA.hs', 'TotalityBootAcyclicB.hs'])],
     multimod_compile, ['TotalityBootAcyclic', '-v0 -O0 -dcore-lint -dstg-lint -dcmm-lint -fwrite-interface -fwrite-totality -Werror=non-total -Werror=totality-pragmas'])
test('TotalityBootAcyclicO2',
     [only_ways(['normal']),
      extra_files(['TotalityBootAcyclicB.hs-boot', 'TotalityBootAcyclicA.hs', 'TotalityBootAcyclicB.hs', 'TotalityBootAcyclic.hs'])],
     multimod_compile, ['TotalityBootAcyclic', '-v0 -O2 -dcore-lint -dstg-lint -dcmm-lint -fwrite-interface -fwrite-totality -Werror=non-total -Werror=totality-pragmas'])
test('TotalityIndexedRecPos', normal, compile, ['-O0 -dcore-lint -dstg-lint -dcmm-lint -Werror=non-total'])
test('TotalityIndexedRecPosO2',
     [only_ways(['normal']), extra_files(['TotalityIndexedRecPos.hs'])],
     multimod_compile, ['TotalityIndexedRecPos', '-v0 -O2 -dcore-lint -dstg-lint -dcmm-lint -Werror=non-total'])
test('TotalitySealedLawPos', normal, compile, ['-O0 -dcore-lint -dstg-lint -dcmm-lint -Werror=non-total'])
test('TotalitySealedLawPosO2',
     [only_ways(['normal']), extra_files(['TotalitySealedLawPos.hs'])],
     multimod_compile, ['TotalitySealedLawPos', '-v0 -O2 -dcore-lint -dstg-lint -dcmm-lint -Werror=non-total'])
test('RetainedPolyFloatBind', normal, compile, ['-O0 -dcore-lint -dstg-lint -dcmm-lint'])
test('RetainedPolyFloatBindO1',
     [only_ways(['normal']), extra_files(['RetainedPolyFloatBind.hs'])],
     multimod_compile, ['RetainedPolyFloatBind', '-v0 -O1 -dcore-lint -dstg-lint -dcmm-lint'])
test('RetainedPolyFloatBindO2',
     [only_ways(['normal']), extra_files(['RetainedPolyFloatBind.hs'])],
     multimod_compile, ['RetainedPolyFloatBind', '-v0 -O2 -dcore-lint -dstg-lint -dcmm-lint'])
test('NativeTickHeadRetained',
     [only_ways(['normal'])],
     compile, ['-O1 -fprof-auto -fprof-late -g2 -dcore-lint -dstg-lint -dcmm-lint'])
test('DependentLinearRetained',
     normal,
     compile, ['-O0 -dcore-lint -dstg-lint -dcmm-lint'])
test('DependentUnboxedUnliftedExtLit',
     normal,
     compile, ['-O0 -dcore-lint -dstg-lint -dcmm-lint'])
test('DependentSyntaxExtCert',
     normal,
     compile, ['-O0 -dcore-lint -dstg-lint -dcmm-lint'])
test('DependentSafeOpenInfer',
     [only_ways(['normal'])],
     compile, ['-O0 -dcore-lint -dstg-lint -dcmm-lint -Wsafe'])
test('DependentUnsafeClosedWarn',
     [req_interp, only_ways(['normal'])],
     compile, ['-O0 -dcore-lint -dstg-lint -dcmm-lint -Wunsafe'])
test('TotalityKindHoldsTypesParam',
     [only_ways(['normal'])],
     compile, ['-O0 -Wnon-positive-datatypes -Werror=non-positive-datatypes -dcore-lint'])
test('DepFunClosedFamilyCapture',
     normal,
     compile, ['-O0 -dcore-lint -dstg-lint -dcmm-lint'])
test('SeqOpaqueRetainedBinder',
     normal,
     compile, ['-O0 -dcore-lint -dstg-lint -dcmm-lint'])
test('UnrelatedRulesFinalCoreSourceTable',
     [only_ways(['normal']), extra_files(['UnrelatedRulesFinalCoreSourceTableProv.hs'])],
     multimod_compile, ['UnrelatedRulesFinalCoreSourceTable', '-v0 -O0 -dcore-lint'])
test('UnrelatedRulesFinalCoreSourceTableNoCode',
     [only_ways(['normal']),
      extra_files(['UnrelatedRulesFinalCoreSourceTableProv.hs', 'UnrelatedRulesFinalCoreSourceTable.hs'])],
     makefile_test, ['UnrelatedRulesFinalCoreSourceTableNoCode'])
test('DependentClassOpInline',
     [only_ways(['normal']),
      extra_files(['DependentClassOpInlineProv.hs', 'DependentClassOpInline.hs'])],
     makefile_test, ['DependentClassOpInline'])
test('TotalityEraseProofCore',
     [only_ways(['normal']),
      extra_files(['TotalityEraseProofCoreProv.hs', 'TotalityEraseProofCore.hs'])],
     makefile_test, ['TotalityEraseProofCore'])
test('DependentBangPatternConCert',
     normal,
     compile, ['-O1 -dcore-lint -dstg-lint'])
test('CoreToStgEtaCastDepFun',
     normal,
     compile, ['-O2 -ferase-total-proofs -dcore-lint -dstg-lint'])
test('SizedLogicalStratification',
     normal,
     compile, ['-O0 -dcore-lint'])
test('OpenWhnfNewtypeBang',
     normal,
     compile, ['-O0 -dcore-lint -dstg-lint'])
test('OpenWhnfNewtypeBangO1',
     [only_ways(['normal']), extra_files(['OpenWhnfNewtypeBang.hs'])],
     multimod_compile, ['OpenWhnfNewtypeBang', '-v0 -O1 -dcore-lint -dstg-lint'])
test('ExistsStuckFamilyPayload',
     normal,
     compile, ['-O0 -dcore-lint -dstg-lint'])
test('ExistsStuckFamilyPayloadO1',
     [only_ways(['normal']), extra_files(['ExistsStuckFamilyPayload.hs'])],
     multimod_compile, ['ExistsStuckFamilyPayload', '-v0 -O1 -dcore-lint -dstg-lint'])
test('ConstrainedFamBoot',
     [extra_files(['ConstrainedFamBootA.hs-boot', 'ConstrainedFamBootA.hs', 'ConstrainedFamBootUse.hs'])],
     multimod_compile, ['ConstrainedFamBoot', '-v0 -dcore-lint'])
test('ConstrainedFamHsig',
     normal,
     backpack_compile, ['-v0 -XDependentTypes -XTypeFamilies -XListTuplePuns -XUndecidableInstances'])
test('TermDepthPromoteKickOut',
     normal,
     compile, ['-O0 -dcore-lint'])
test('TotalitySizeSummary',
     normal,
     compile, ['-O0 -dcore-lint'])
test('TotalitySizeSummaryO1',
     [only_ways(['normal']), extra_files(['TotalitySizeSummary.hs'])],
     multimod_compile, ['TotalitySizeSummary', '-v0 -O1 -dcore-lint'])
test('TotalitySizeSummaryO2',
     [only_ways(['normal']), extra_files(['TotalitySizeSummary.hs'])],
     multimod_compile, ['TotalitySizeSummary', '-v0 -O2 -dcore-lint'])
test('TotalityPartialAppRec',
     normal,
     compile, ['-O0 -dcore-lint'])
test('TotalityLogicalCertifyDag',
     normal,
     compile, ['-O0 -dcore-lint'])
test('LargeElimLeftToRight', normal, compile, ['-dcore-lint'])
test('LargeElimCaseOf', normal, compile, ['-dcore-lint'])
test('SynonymSpecifiedMatchability', normal, compile, ['-dcore-lint'])
test('SynonymInferredMatchability', normal, compile, ['-dcore-lint'])
test('FamilyResultMatchability', normal, compile, ['-dcore-lint'])
test('DataFamLocalClassInstance', normal, compile, ['-dcore-lint'])
test('DataFamLocalFieldInstance', normal, compile, ['-dcore-lint'])
test('DataFamLocalStandaloneDeriving', normal, compile, ['-dcore-lint'])
test('DataFamLocalImportedValue',
     [extra_files(['DataFamLocalImportedValueLib.hs'])],
     multimod_compile, ['DataFamLocalImportedValue', '-v0 -dcore-lint'])
test('ClosedCallNoTimeLimit', extra_hc_opts('-v0'), compile, [''])

test('LogicalJoinMode', normal, compile, ['-O0 -dcore-lint -dstg-lint'])
test('LogicalJoinModeO2', [only_ways(['normal']), extra_files(['LogicalJoinMode.hs'])],
     multimod_compile, ['LogicalJoinMode', '-v0 -O2 -dcore-lint -dstg-lint'])
test('GAcoDTsOrdinaryPatterns', normal, compile, [''])
test('LocalWorkerWrapper',
     [extra_files(['LocalWorkerWrapperProv.hs'])],
     multimod_compile, ['LocalWorkerWrapper', '-v0 -O0 -dcore-lint -dstg-lint'])
test('LocalWorkerWrapperO2',
     [only_ways(['normal']),
      extra_files(['LocalWorkerWrapperProv.hs', 'LocalWorkerWrapper.hs'])],
     multimod_compile, ['LocalWorkerWrapper', '-v0 -O2 -dcore-lint -dstg-lint'])
test('LocalRecClosure', normal, compile, ['-O0 -dcore-lint -dstg-lint'])
test('LocalRecClosureO2',
     [only_ways(['normal']), extra_files(['LocalRecClosure.hs'])],
     multimod_compile, ['LocalRecClosure', '-v0 -O2 -dcore-lint -dstg-lint'])
test('MutualLargeElim',
     [extra_files(['MutualLargeElimProv.hs'])],
     multimod_compile, ['MutualLargeElim', '-v0 -O0 -dcore-lint -dstg-lint'])
test('MutualLargeElimO2',
     [only_ways(['normal']),
      extra_files(['MutualLargeElimProv.hs', 'MutualLargeElim.hs'])],
     multimod_compile, ['MutualLargeElim', '-v0 -O2 -dcore-lint -dstg-lint'])
test('NativeNewtypeRetainedSig', normal, compile, ['-dcore-lint -dstg-lint'])
test('NativeNewtypeRetainedFieldCase', normal, compile, ['-dcore-lint -dstg-lint'])
test('NativeNewtypeRetainedFieldIface',
     [extra_files(['NativeNewtypeRetainedFieldIfaceProv.hs'])],
     multimod_compile, ['NativeNewtypeRetainedFieldIface', '-v0 -dcore-lint -dstg-lint'])
test('NativeOpenEvalListCaf', normal, compile, ['-O0 -dcore-lint -dstg-lint'])
test('NativeOpenEvalListCafO2',
     [only_ways(['normal']),
      extra_files(['NativeOpenEvalListCaf.hs'])],
     multimod_compile, ['NativeOpenEvalListCaf', '-v0 -O2 -dcore-lint -dstg-lint'])
test('NativeOpenEvalBuildDepElem',
     [only_ways(['normal'])],
     compile, ['-O2 -dcore-lint -dstg-lint'])
test('TotalityKindPolyIndexNegPos',
     normal,
     compile, ['-O0 -Werror=non-total -fwrite-totality -ftotality-scope=all -dcore-lint -dstg-lint'])
test('TotalityKindPolyIndexNegPosO2',
     [only_ways(['normal']),
      extra_files(['TotalityKindPolyIndexNegPos.hs'])],
     multimod_compile, ['TotalityKindPolyIndexNegPos', '-v0 -O2 -Werror=non-total -fwrite-totality -ftotality-scope=all -dcore-lint -dstg-lint'])
test('NativeSourceTableLargeNoPatSyn',
     [extra_files(['NativeSourceTableLargeNoPatSynProv.hs'])],
     multimod_compile, ['NativeSourceTableLargeNoPatSyn', '-v0 -O0 -dcore-lint -dstg-lint'])
test('NativeSourceTableLargeNoPatSynO2',
     [only_ways(['normal']),
      extra_files(['NativeSourceTableLargeNoPatSyn.hs', 'NativeSourceTableLargeNoPatSynProv.hs'])],
     multimod_compile, ['NativeSourceTableLargeNoPatSyn', '-v0 -O2 -dcore-lint -dstg-lint'])
test('NativeDependentCaseKindAnchor',
     normal,
     compile, ['-O0 -dcore-lint -dstg-lint'])
test('NativeDependentCaseKindAnchorO2',
     [only_ways(['normal']),
      extra_files(['NativeDependentCaseKindAnchor.hs'])],
     multimod_compile, ['NativeDependentCaseKindAnchor', '-v0 -O2 -dcore-lint -dstg-lint'])
test('NativeEmptyScrutineeGivenEvBinds',
     normal,
     compile, ['-O0 -dcore-lint -dstg-lint'])
test('NativeEmptyScrutineeGivenEvBindsO2',
     [only_ways(['normal']),
      extra_files(['NativeEmptyScrutineeGivenEvBinds.hs'])],
     multimod_compile, ['NativeEmptyScrutineeGivenEvBinds', '-v0 -O2 -dcore-lint -dstg-lint'])
test('NativeKnownConRetainedFold',
     [only_ways(['normal']),
      extra_files(['NativeKnownConRetainedFold.hs'])],
     makefile_test, ['NativeKnownConRetainedFold'])
test('NativeSpecConstrStaticIndex',
     [only_ways(['normal']),
      extra_files(['NativeSpecConstrStaticIndex.hs'])],
     makefile_test, ['NativeSpecConstrStaticIndex'])
test('NativeDeadForeachAndTagPrune',
     [only_ways(['normal']),
      extra_files(['NativeDeadForeachAndTagPrune.hs'])],
     makefile_test, ['NativeDeadForeachAndTagPrune'])
test('NativeWorkWrapKeptSelfCall',
     [only_ways(['normal'])],
     compile, ['-O2 -fno-erase-total-proofs -fno-zap-coercions -dcore-lint -dstg-lint'])
test('NativeWorkWrapDeepCoVarDag',
     [only_ways(['normal'])],
     compile, ['-O2 -fno-erase-total-proofs -fno-zap-coercions -dcore-lint -dstg-lint'])
test('NativeWorkWrapDropDeadPromoted',
     [only_ways(['normal']),
      extra_files(['NativeWorkWrapDropDeadPromoted.hs'])],
     makefile_test, ['NativeWorkWrapDropDeadPromoted'])
test('TotalityClassPositivity', normal, compile, ['-O0 -dcore-lint -Werror=non-total'])
test('TotalityLaterInstance',
     [extra_files(['TotalityLaterInstanceDecls.hs'])],
     multimod_compile, ['TotalityLaterInstance', '-v0 -O0 -dcore-lint -fwrite-interface -fwrite-totality -Werror=non-total'])
test('TotalityFamilyEquations', normal, compile, ['-O0 -dcore-lint -Werror=non-total'])
test('TotalityGenericStuckField',
     [extra_files(['TotalityGenericStuckFieldProv.hs'])],
     multimod_compile, ['TotalityGenericStuckField', '-v0 -O0 -dcore-lint -fwrite-interface -fwrite-totality'])
test('TotalityBootAbstract',
     [extra_files(['TotalityBootAbstractK.hs-boot', 'TotalityBootAbstractK.hs', 'TotalityBootAbstractT.hs'])],
     multimod_compile, ['TotalityBootAbstract', '-v0 -O0 -dcore-lint -fwrite-interface -fwrite-totality -Werror=non-total'])
test('TotalityGenericHigherKind', normal, compile, ['-O0 -dcore-lint -Werror=non-total'])
test('TotalityLargeProjection', normal, compile, ['-O0 -dcore-lint -Werror=non-total'])
test('TotalityLargeProjectionOpen', normal, compile, ['-O0 -dcore-lint -Werror=non-total'])
test('TotalityLawfulInstances', normal, compile, ['-O0 -dcore-lint -Werror=non-total'])
test('TotalityManyCasts',
     [only_ways(['normal']),
      collect_compiler_stats('bytes allocated', 5),
      pre_cmd('./genTotalityManyCasts'),
      extra_files(['genTotalityManyCasts'])],
     multimod_compile, ['TotalityManyCasts', '-v0 -O0 -fno-code -fwrite-totality -fwrite-interface'])
test('TotalityOpenFamilyClass', normal, compile, ['-O0 -dcore-lint -Werror=non-total'])
test('TotalityPolyFieldSubterm',
     normal,
     compile, ['-XGHC2024 -O0 -Werror=non-total -fwrite-totality -dcore-lint -dstg-lint'])
test('TotalityPolyFieldSubtermO2',
     [only_ways(['normal']),
      extra_files(['TotalityPolyFieldSubterm.hs'])],
     multimod_compile, ['TotalityPolyFieldSubterm', '-v0 -XGHC2024 -O2 -Werror=non-total -fwrite-totality -dcore-lint -dstg-lint'])
test('MatchabilityTypeSynonyms',
     [extra_files(['MatchabilityTypeSynonymsExplicit.hs', 'MatchabilityTypeSynonymsSized.hs'])],
     multimod_compile,
     ['MatchabilityTypeSynonyms', '-v0 -package ghc-experimental -package ghc-prim -Wunticked-promoted-constructors -Werror'])
test('SynthNamesGroups',
     [req_th, only_ways(['normal']), extra_files(['SynthNamesGroupsLib.hs'])],
     multimod_compile, ['SynthNamesGroups', '-v0 -dynamic'])

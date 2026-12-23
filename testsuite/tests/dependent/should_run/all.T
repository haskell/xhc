# Long-running tests come first. The driver starts tests in file order, and
# this directory runs last, so a long test near the end of the file finishes
# after all the others. Keep the slowest tests here, longest first.

test('NativeIndexedFin', extra_files(['NativeIndexedFinGate.hs', 'NativeLinearIndexColumns.hs', 'NativeGeneralGadtOperandProvider.hs', 'NativeIndexedOperandWire.hs', 'NativeRetainedAsPattern.hs', 'NativeIndexedConsProof.hs', 'NativeIndexedFinExtra.hs', 'PackedVecLibrary.hs', 'ParameterizedIndexLibrary.hs', 'FinitePosition.hs', 'FinitePositionClient.hs', 'ListCursor.hs', 'AlignedList.hs', 'CursorClient.hs']), multimod_compile_and_run, ['NativeIndexedFin', '-fwrite-source-equations -Werror=incomplete-patterns'])
test('NativeSameModuleClosurePlug', [req_th, extra_files(['NativeSameModuleClosurePlugProvider.hs', 'NativeSameModuleClosurePlugRev.hs', 'NativeSameModuleClosurePlugPrenex.hs', 'NativeSameModulePrunedSplice.hs', 'NativeSameModuleNamedAndSigma.hs'])], multimod_compile_and_run, ['NativeSameModuleClosurePlug', ''])
test('NativeRetainedPackage', extra_files(['NativePackageOperand.hs', 'NativeDefaultO1InterfaceProducer.hs', 'QuantifiedGadtIndex.hs', 'ListVectorClient.hs', 'StoredVector.hs', 'ConservedPartition.hs', 'DependentPair.hs', 'DependentProjection.hs', 'PackedVecLibrary.hs', 'RetainedNat.hs', 'PackedLength.hs', 'PackedProjection.hs', 'RetainedWitness.hs', 'RetainedProjection.hs', 'NativeRetainedPackageProviders.hs', 'NativeRetainedPackageClients.hs']), multimod_compile_and_run, ['NativeRetainedPackage', '-Wno-inaccessible-code -Wno-overlapping-patterns'])
test('NativeCheckedClosure', extra_files(['NativeCheckedClosureProvider.hs', 'NativeCheckedClosureDoubleProvider.hs', 'NativeCheckedClosureDoubleNamed.hs', 'NativeCheckedLookupProvider.hs', 'NativeLocalLookup.hs', 'NativeCheckedPlugSubstUProvider.hs', 'NativeCheckedClosureCases.hs', 'NativeCheckedClosureNamedSubstProvider.hs', 'NativeCheckedClosureNamedSubstClient.hs', 'NativeCheckedClosureUntypedSigmaProvider.hs', 'NativeCheckedClosureUntypedSigmaClient.hs']), multimod_compile_and_run, ['NativeCheckedClosure', '-fwrite-source-equations -fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeOrdinaryInline', extra_files(['PackedVecLibrary.hs', 'ParameterizedIndexLibrary.hs', 'FinitePosition.hs', 'RecursiveJobs.hs', 'NativeOrdinaryInlineProvider.hs', 'NativeOrdinaryInlineLocalProducer.hs', 'NativeOrdinaryInlinePackages.hs', 'NativeOrdinaryInlineFin.hs', 'NativeOrdinaryInlinableWork.hs']), multimod_compile_and_run, ['NativeOrdinaryInline', '-fwrite-source-equations -fpedantic-bottoms'])
test('NativeRetainedCast', extra_files(['ParameterizedIndexLibrary.hs', 'PackedVecLibrary.hs', 'NativeRetainedCastDomainWorker.hs', 'NativeRetainedCastHReflLib.hs']), multimod_compile_and_run, ['NativeRetainedCast', ''])

test('NativeSourceTable',
     [omit_ways(['optasm', 'optllvm']),
      extra_files(['ClosedTableLibrary.hs', 'PackedVecLibrary.hs'])],
     multimod_compile_and_run,
     ['NativeSourceTable', '-fomit-interface-pragmas -fno-write-if-simplified-core'])

test('NativeFunctionIndex', [omit_ways(ghci_ways), extra_files(['BookIsomorphism.hs', 'FunctionFieldLibrary.hs', 'FunctionFieldClient.hs', 'ConstructorCallClient.hs', 'PackedVecLibrary.hs', 'NativeFunctionIndexIsoIdentity.hs', 'NativeFunctionIndexIso.hs'])], multimod_compile_and_run, ['NativeFunctionIndex', ''])
test('NativeNestedPackagePat', [req_th, extra_files(['NativeGadtRetainedSumProvider.hs', 'NativeNestedPackagePatProvider.hs', 'PackedVecLibrary.hs'])], multimod_compile_and_run, ['NativeNestedPackagePat', '-Werror=incomplete-patterns -Werror=overlapping-patterns -package template-haskell'])
test('NativePromotedClassBoundary', [omit_ways(ghci_ways), extra_files(['MappingWorker.hs', 'PreludeMappingProof.hs', 'ImplicitVector.hs', 'ScopedClassMethod.hs', 'RetainedNaturals.hs', 'PackedVecLibrary.hs', 'promoted-class/ChooseTarget.hs', 'promoted-class/ChooseControl.hs', 'promoted-class/MappingTags.hs', 'promoted-class/MappingScope.hs', 'promoted-class/DirectMappingProvider.hs', 'promoted-class/DirectMappingControl.hs', 'promoted-class/ChooseEvidence.hs', 'promoted-class/stored-dictionary/StoredEvidence.hs', 'promoted-class/stored-dictionary/Selector.hs', 'promoted-class/stored-dictionary/FoldCell.hs', 'NativePromotedClassAltProv.hs', 'NativePromotedClassAltControl.hs', 'NativePromotedClassEvidencePromoted.hs', 'NativePromotedClassSpecialise.hs'])], multimod_compile_and_run, ['NativePromotedClassBoundary', ''])

test('NativeListBoundary',
     extra_files(['PackedVecLibrary.hs', 'OrdinaryVecClient.hs']),
     multimod_compile_and_run,
     ['NativeListBoundary', '-fomit-interface-pragmas -fno-write-if-simplified-core'])

test('NativeConstrainedFamilyRules', extra_files(['NativeConstrainedFamilyRulesProvider.hs', 'PackedVecLibrary.hs', 'ParameterizedIndexLibrary.hs', 'FinitePosition.hs']), multimod_compile_and_run, ['NativeConstrainedFamilyRules', '-fwrite-source-equations'])
test('NativeOpenIndexedAppend', [req_interp, req_rts_linker, omit_ways(prof_ways + ghci_ways), extra_files(['PackedVecLibrary.hs', 'OpenVectorAppend.hs', 'OrdinaryOpenVectorAppend.hs', 'NativeOpenIndexedAppendExtra.hs'])], multimod_compile_and_run, ['NativeOpenIndexedAppend', '-fwrite-source-equations -Werror=inaccessible-code ' + config.ghc_th_way_flags])
test('NativeOpenZipRows', extra_files(['PackedVecLibrary.hs', 'ZipLengthSource.hs', 'ZipRows.hs', 'OrdinaryZipRows.hs', 'NativeOpenZipRowsVariants.hs', 'NativeOpenZipRowsLaws.hs']), multimod_compile_and_run, ['NativeOpenZipRows', '-fwrite-source-equations -fomit-interface-pragmas -fno-write-if-simplified-core -Werror=inaccessible-code'])

test('NativeClosedIndexedVec',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['IndexedVec.hs', 'ExistentialVec.hs', 'NativeClosedVectorPair.hs',
                   'NativeClosedIndexedRoute.hs', 'VectorSplitObservation.hs', 'PackedVecLibrary.hs'])],
     multimod_compile_and_run,
     ['NativeClosedIndexedVec', config.ghc_th_way_flags])

test('NativeIndexedGadtFieldsRun', extra_files(['PackedVecLibrary.hs', 'NativeIndexedGadtFieldsProvider.hs', 'NativeNonuniformGadtFieldsProvider.hs', 'NativeIndexedGadtFields.hs']), multimod_compile_and_run, ['NativeIndexedGadtFields', ''])

# Existing native tests in dependent/should_run (decoupled from docs/)
test('T11964', normal, multimod_compile, ['T11964', '-v0'])
test('NativeOpenPairCoercion',
     [req_process, req_host_target_ghc, only_ways(['normal']),
      extra_files(['NativeOpenPairCoercionUsage.hs', 'NativeOpenPairCoercionWorker.hs']),
      extra_run_opts(f'"{config.libdir}"')],
     compile_and_run, ['-package ghc -package transformers'])
test('NativeOpenCharGhci',
     extra_files(['OpenAlias.hs', 'OpenProducer.hs', 'OpenSource.hs']),
     ghci_script, ['NativeOpenCharGhci.script'])
test('NativeOpenRetry',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['NativeOpenRetryLib.hs', 'RetryCharacters.hs'])],
     multimod_compile_and_run,
     ['NativeOpenRetry', '-Wno-partial-type-signatures ' + config.ghc_th_way_flags])
test('NativeClosedChar',
     [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['NativeClosedCharLib.hs'])],
     multimod_compile_and_run,
     ['NativeClosedChar', '-Werror=unused-imports ' + config.ghc_th_way_flags])
test('NativeClosedOverloadedString',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['NativeClosedOverloadedStringLib.hs'])],
     multimod_compile_and_run,
     ['NativeClosedOverloadedString', '-package text -Werror=missing-body-imports -dcore-lint -dstg-lint ' + config.ghc_th_way_flags])
test('NativeClosedLists',
     [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['NativeClosedListsLib.hs'])],
     multimod_compile_and_run,
     ['NativeClosedLists', '-Werror=unused-imports -Wno-partial-type-signatures ' + config.ghc_th_way_flags])
test('NativeClosedLazyParcel',
     [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['LazyParcel.hs'])],
     multimod_compile_and_run, ['NativeClosedLazyParcel', config.ghc_th_way_flags])
test('NativeClosedEnums',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['NativeClosedEnumA.hs', 'NativeClosedEnumB.hs', 'NativeClosedEnumReexport.hs', 'FiniteTree.hs'])],
     multimod_compile_and_run,
     ['NativeClosedEnums', '-Werror=unused-imports ' + config.ghc_th_way_flags])
test('NativeClosedIndexed',
     [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['IndexedMark.hs'])],
     multimod_compile_and_run,
     ['NativeClosedIndexed', config.ghc_th_way_flags])
test('NativeClosedCompoundLists',
     [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['NativeClosedCompoundListsLib.hs'])],
     multimod_compile_and_run,
     ['NativeClosedCompoundLists', config.ghc_th_way_flags])
test('NativeClosedResponseNames', [req_interp, req_rts_linker, only_ways(['normal'])],
     compile, [config.ghc_th_way_flags])
test('NativeClosedChoices',
     [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['NativeClosedChoiceLib.hs'])],
     multimod_compile_and_run,
     ['NativeClosedChoices', config.ghc_th_way_flags])
test('NativeNumeralGhci',
     extra_files(['PackedVecLibrary.hs']),
     ghci_script, ['NativeNumeralGhci.script'])
test('NativeInferredFamilyGhci', normal, ghci_script, ['NativeInferredFamilyGhci.script'])
test('NativeLetIndependentRule',
     [omit_ways(['optasm', 'optllvm']),
      extra_files(['PackedVecLibrary.hs'])],
     multimod_compile_and_run,
     ['NativeLetIndependentRule', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeClosedSum',
     [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['NativeClosedSumLib.hs'])],
     multimod_compile_and_run,
     ['NativeClosedSum', '-Werror=unused-imports ' + config.ghc_th_way_flags])
test('NativeClosedNestedExpected',
     [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['NativeClosedSumLib.hs'])],
     multimod_compile_and_run,
     ['NativeClosedNestedExpected', config.ghc_th_way_flags])
test('NativeTypeLambdaReify',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['TypeLambda.hs', 'NativeTypeLambdaReifyClient.hs'])],
     multimod_compile, ['NativeTypeLambdaReifyClient', '-v0 ' + config.ghc_th_way_flags])
test('NativeCSEProjection',
     [omit_ways(ghci_ways), extra_files(['NativeCSEProjectionLib.hs'])],
     multimod_compile_and_run, ['NativeCSEProjection', '-O1'])
test('NativeStrictNamedCase', normal, compile_and_run, [''])
test('NativeStrictIndexedCaseMerge', normal, compile_and_run, ['-O2 -Werror=incomplete-patterns'])
test('NativeReflectionShow', normal, compile_and_run, [''])
test('NativePercentArrowQuote',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['NativePercentArrowProvider.hs'])],
     multimod_compile, ['NativePercentArrowQuote', '-v0 ' + config.ghc_th_way_flags])
test('NativeTypeCaseReify',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['NativeCase.hs', 'NativeNestedCase.hs', 'OpenMapWorker.hs'])],
     multimod_compile, ['NativeTypeCaseReify', '-v0 ' + config.ghc_th_way_flags])
test('NativeExistentialBeta',
     [req_host_target_ghc, unless(have_ncg(), skip), omit_ways(ghci_ways)],
     compile_and_run, ['-O1'])
test('NativeSpecialiseZip',
     [omit_ways(ghci_ways), extra_files(['NativeSpecialiseZipProvider.hs'])],
     multimod_compile_and_run, ['NativeSpecialiseZip', '-O2'])

# Converted Group (b) (+ merged Group (a)) native tests
test('NativeMapWitnessInference', [omit_ways(ghci_ways), extra_files(['NativeMapWitnessLib.hs', 'MapRuleReplacement.hs'])], multimod_compile_and_run, ['NativeMapWitnessInference', '-O1 -Wno-inline-rule-shadowing'])
test('NativeOpenIdentity', extra_files(['OpenAlias.hs', 'OpenProducer.hs', 'OpenSource.hs', 'RuntimeOrdering.hs', 'OrderingPayload.hs', 'IndexedPrefix.hs', 'IndexedPrefixClient.hs', 'NativeOpenIdentityExtra.hs']), multimod_compile_and_run, ['NativeOpenIdentity', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeStructuralCountdown', extra_files(['NativeStructuralCountdownLib.hs']), multimod_compile_and_run, ['NativeStructuralCountdown', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeGadtImplicitSource', extra_files(['NativeGadtImplicitSourceDep.hs', 'NativeGadtImplicitSourceNoReq.hs', 'NativeGadtImplicitSourceExplicit.hs', 'NativeGadtImplicitSourceOrdinary.hs']), multimod_compile, ['NativeGadtImplicitSource', '-v0 -fomit-interface-pragmas'])
test('NativeOrdinaryGadtSource', extra_files(['NativeOrdinaryGadtSourceTree.hs', 'NativeOrdinaryGadtSourceMixed.hs']), multimod_compile_and_run, ['NativeOrdinaryGadtSource', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeLocalBooleanResult', extra_files(['NativeLocalBooleanResultLib.hs']), multimod_compile_and_run, ['NativeLocalBooleanResult', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeKeyTree', [req_th, req_interp, req_rts_linker, omit_ways(prof_ways + ghci_ways), extra_files(['SameGroupKeyTreeProof.hs', 'NativeKeyTreeProofFirst.hs', 'NativeKeyTreeTypesSplice.hs', 'NativeKeyTreeWorkersSplice.hs', 'NativeKeyTreeUncheckedNodes.hs'])], multimod_compile_and_run, ['NativeKeyTree', '-fomit-interface-pragmas -fno-write-if-simplified-core ' + config.ghc_th_way_flags])
test('NativeImportedFamily', extra_files(['ImportedFamilyProvider.hs', 'ImportedFamily.hs', 'MixedFamily.hs', 'FamilySignature.hs', 'NativeImportedFamilyDictWithout.hs', 'NativeImportedFamilyAssocWorker.hs', 'NativeImportedFamilyAssocEq.hs']), multimod_compile_and_run, ['NativeImportedFamily', ''])
test('NativeOpenConstructor', extra_files(['OpenConstructorWorker.hs', 'OpenConstructorSource.hs', 'SpineWorker.hs', 'NativeOpenConstructorLargerWorker.hs', 'NativeOpenConstructorResiduals.hs', 'NativeOpenConstructorDisjointWorker.hs', 'NativeOpenConstructorDisjointRules.hs', 'NativeOpenConstructorExtraProofs.hs']), multimod_compile_and_run, ['NativeOpenConstructor', ''])
test('NativeOpenConstructorHelpers', extra_files(['SpineWorker.hs', 'NativeOpenConstructorHelpersResidual.hs', 'NativeOpenConstructorHelpersProvider.hs', 'NativeOpenConstructorHelpersBridge.hs', 'NativeOpenIndexedSubstSyntax.hs']), multimod_compile, ['NativeOpenConstructorHelpers', '-v0 -fno-write-if-simplified-core'])
test('NativeOpenBuild', extra_files(['OpenBuildWorker.hs', 'OpenBuildSource.hs', 'NativeOpenBuildControls.hs', 'NativeOpenBuildVisible.hs', 'NativeOpenBuildDisjointWorker.hs', 'NativeOpenBuildExtra.hs']), multimod_compile_and_run, ['NativeOpenBuild', '-freduction-depth=300'])
test('NativeOpenMap', [req_interp, req_rts_linker, omit_ways(prof_ways), extra_files(['OpenMapWorker.hs', 'OpenMapSource.hs', 'OpenMapProof.hs', 'SpineWorker.hs', 'ClosedTableLibrary.hs', 'NativeOpenMapEmptyRule.hs'])], multimod_compile, ['NativeOpenMap', '-v0 -fomit-interface-pragmas -fno-write-if-simplified-core ' + config.ghc_th_way_flags])
test('NativeBinaryEnum', [req_interp, req_rts_linker, omit_ways(prof_ways + ghci_ways), extra_files(['NativeBinaryEnumCert.hs', 'NativeBinaryEnumPrefix.hs', 'NativeBinaryEnumProof.hs'])], multimod_compile_and_run, ['NativeBinaryEnum', '-fomit-interface-pragmas -fno-write-if-simplified-core ' + config.ghc_th_way_flags])
test('NativeClosedMethodApartness', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['NativeClosedMethodApartnessOperand.hs', 'NativeClosedMethodApartnessOrigin.hs', 'NativeClosedMethodApartnessObserved.hs', 'NativeClosedMethodApartnessDead.hs', 'NativeClosedMethodApartnessEmpty.hs', 'NativeClosedMethodApartnessInactive.hs', 'NativeClosedMethodApartnessOpaque.hs'])], multimod_compile_and_run, ['NativeClosedMethodApartness', config.ghc_th_way_flags])
test('NativeOpenInstalledDropWhile', [req_interp, req_rts_linker, extra_files(['NativeOpenSpanShapes.hs', 'PreludeMapLengthSize.hs', 'PreludeMapLengthSource.hs', 'PreludeAppendLengthSource.hs', 'PreludeFilterSource.hs', 'PreludeFilterLengthProof.hs', 'PreludeFilterRuntime.hs', 'PreludeFilterAppendProof.hs', 'PreludeTakeWhile.hs', 'PreludeDropWhileSource.hs', 'PreludeDropWhileProof.hs', 'PreludeSpanSource.hs', 'PreludeSpanProof.hs', 'PreludeFilterCutoff.hs', 'NativeOpenDropWhileWalkShapes.hs', 'NativeOpenDropWhileSpanClient.hs'])], multimod_compile_and_run, ['NativeOpenInstalledDropWhile', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeOpenUserGuardedTail', extra_files(['NativeOpenUserGuardedTailLib.hs', 'NativeOpenUserGuardedTailAlias.hs']), multimod_compile_and_run, ['NativeOpenUserGuardedTail', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeOpenConcreteGuardedList', extra_files(['ConcreteGuardedList.hs', 'ConcreteGuardedListSource.hs', 'ConcreteGuardedListProof.hs']), multimod_compile_and_run, ['NativeOpenConcreteGuardedList', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeOpenInstalledAppend', extra_files(['PreludeAppendLengthSource.hs', 'PreludeAppendLengthProof.hs', 'PreludeMapAppendProof.hs', 'PreludeMapCompositionSource.hs', 'PreludeMapCompositionProof.hs', 'PreludeMapLengthSize.hs', 'PreludeMapLengthSource.hs', 'PreludeMapLengthProof.hs']), multimod_compile_and_run, ['NativeOpenInstalledAppend', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeOpenInstalledReverse', [req_interp, req_rts_linker, extra_files(['PreludeReverseLengthSource.hs', 'PreludeReverseLengthProof.hs', 'PreludeAppendLengthSource.hs', 'PreludeMapLengthSize.hs', 'PreludeMapLengthSource.hs', 'PreludeMapLengthProof.hs', 'NativeOpenInstalledReverseProducer.hs', 'NativeOpenInstalledReverseExtra.hs'])], multimod_compile_and_run, ['NativeOpenInstalledReverse', '-fwrite-source-equations -fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeLocalListAccumulator', extra_files(['NativeLocalListAccumulatorLib.hs', 'NativeLocalListAccumulatorRevSource.hs', 'NativeLocalListAccumulatorRevProof.hs']), multimod_compile_and_run, ['NativeLocalListAccumulator', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeRevExplicitListO2', [omit_ways(ghci_ways), extra_files(['NativeRevExplicitListO2Ops.hs', 'NativeRevExplicitListO2RetainedOps.hs', 'NativeRevExplicitListO2BoxMod.hs', 'NativeRevExplicitListO2Shunt.hs', 'NativeRevExplicitListO2MapGuard.hs'])], multimod_compile_and_run, ['NativeRevExplicitListO2', '-O2 -fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeOpenPreludeZipWith', [omit_ways(ghci_ways), extra_files(['PreludeZipWithSource.hs', 'PreludeZipWithProof.hs', 'PreludeZipWithLengthProof.hs', 'PreludeMapLengthSize.hs', 'PreludeMapLengthSource.hs', 'PreludeMapLengthProof.hs', 'PreludeZipSource.hs', 'PreludeZipProof.hs', 'PreludeZipRuntime.hs', 'PreludeZipMapRuntime.hs', 'ZipMinimum.hs', 'NativeOpenZipDemandControls.hs', 'NativeOpenPreludeZipWithFoldProvider.hs', 'NativeOpenPreludeZipWithFoldRule.hs', 'NativeOpenPreludeZipWithFoldProof.hs'])], multimod_compile_and_run, ['NativeOpenPreludeZipWith', '-fwrite-source-equations'])
test('NativeInferredSourceOperands', extra_files(['PackedVecLibrary.hs', 'NativeInferredSourceOperandsLib.hs']), multimod_compile_and_run, ['NativeInferredSourceOperands', '-fwrite-source-equations -fno-enable-rewrite-rules -fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeOpenMinimum', [req_th, req_interp, req_rts_linker, omit_ways(prof_ways + ghci_ways), extra_files(['PreludeMapLengthSize.hs', 'PreludeZipMapRuntime.hs', 'PreludeZipRuntime.hs', 'ZipMinimum.hs', 'NativeOpenMinimumDormantRule.hs'])], multimod_compile_and_run, ['NativeOpenMinimum', config.ghc_th_way_flags])
test('NativeStructuralCarriedArgs', extra_files(['NativeStructuralCarriedArgsWorker.hs']), multimod_compile_and_run, ['NativeStructuralCarriedArgs', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeIndependentConstructorRows', extra_files(['NativeIndependentConstructorRowsIndep.hs', 'NativeIndependentConstructorRowsGuarded.hs']), multimod_compile_and_run, ['NativeIndependentConstructorRows', '-fomit-interface-pragmas'])
test('NativeStructuralSizePredicate', extra_files(['NativeStructuralSizePredicateCount.hs']), multimod_compile_and_run, ['NativeStructuralSizePredicate', '-fomit-interface-pragmas'])
test('NativeOpenMonus', extra_files(['PreludeMapLengthSize.hs', 'NativeOpenMonusSource.hs', 'NativeOpenMonusVariants.hs']), multimod_compile_and_run, ['NativeOpenMonus', '-fwrite-source-equations -fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeSizeListNoDescent', extra_files(['PreludeMapLengthSize.hs', 'NativeSizeListNoDescentSource.hs']), multimod_compile, ['NativeSizeListNoDescentSource', '-v0'])
test('NativeRetainedFamilyGiven', extra_files(['PackedVecLibrary.hs', 'NativeRetainedFamilyGiven.hs', 'NativeRetainedTailGiven.hs', 'NativeRetainedFamilyGivenAll.hs']), multimod_compile, ['NativeRetainedFamilyGivenAll', '-v0'])
test('RetainedConstraintFamily', extra_files(['RetainedConstraintFamilyProv.hs']),
     multimod_compile_and_run, ['RetainedConstraintFamily', '-v0 -dcore-lint -dstg-lint'])
test('NativeOpenListFoldr', extra_files(['ListFoldrSource.hs', 'ListFoldrProof.hs', 'PreludeFoldrProof.hs', 'PreludeAppendLengthSource.hs', 'PreludeMapLengthSize.hs', 'PreludeMapLengthSource.hs', 'PreludeMapLengthProof.hs', 'NativeOpenListFoldrProducer.hs', 'NativeOpenListFoldrConcrete.hs', 'NativeOpenListFoldrExtra.hs']), multimod_compile_and_run, ['NativeOpenListFoldr', '-fwrite-source-equations -fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeOpenEitherFmap', extra_files(['PreludeFmapEitherProof.hs', 'OrdinaryEitherMapping.hs', 'CheckedEitherInput.hs', 'NativeOpenEitherFmapProducer.hs', 'NativeOpenEitherFmapBranch.hs', 'either-fmap-overlap-source']), multimod_compile_and_run, ['NativeOpenEitherFmap', '-ieither-fmap-overlap-source'])
test('NativeOpenTheseFmap', extra_files(['These.hs', 'TheseMapping.hs', 'OrdinaryTheseMapping.hs', 'Row.hs', 'RowProof.hs', 'NativeOpenTheseFmapUniformRow.hs', 'NativeOpenTheseFmapUniform.hs']), multimod_compile_and_run, ['NativeOpenTheseFmap', ''])
test('NativePolyNestedDomainOpenEq', extra_files(['NativePolyNestedDomainOpenEqProvider.hs', 'NativePolyNestedDomainOpenEqReverse.hs']), multimod_compile_and_run, ['NativePolyNestedDomainOpenEq', '-Wall -Wno-name-shadowing -Werror'])
test('NativeMultiParamMethodOpenEq', extra_files(['NativeMultiParamMethodOpenEqProvider.hs']), multimod_compile_and_run, ['NativeMultiParamMethodOpenEq', '-Wall -Wno-name-shadowing -Werror'])
test('NativeRetainedNatural', extra_files(['RetainedNaturals.hs', 'RetainedNaturalClient.hs', 'RetainedCharacters.hs', 'RetainedCharacterClient.hs', 'NativeRetainedCharChecked.hs']), multimod_compile_and_run, ['NativeRetainedNatural', ''])
test('NativeOpenRetryInterface', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['RetryCharacters.hs', 'NativeOpenRetryInterfaceProducer.hs'])], multimod_compile_and_run, ['NativeOpenRetryInterface', '-Wno-partial-type-signatures ' + config.ghc_th_way_flags])
test('NativeClosedLength', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['ClosedLengthProducer.hs'])], multimod_compile_and_run, ['NativeClosedLength', '-Werror=unused-imports ' + config.ghc_th_way_flags])
test('NativeClosedWitnessedBatch', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['WitnessedBatch.hs', 'RectangularTable.hs', 'IndexedVec.hs', 'ExistentialVec.hs', 'NativeClosedWitnessedBatchExtra.hs'])], multimod_compile_and_run, ['NativeClosedWitnessedBatch', '-fomit-interface-pragmas -fno-write-if-simplified-core ' + config.ghc_th_way_flags])
test('NativeKnownPair', extra_files(['NativeKnownPairProvider.hs']), multimod_compile_and_run, ['NativeKnownPair', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeRetainedTypeWitness', extra_files(['NativeRetainedTypeWitnessLib.hs', 'NativeRetainedTypeOperand.hs']), multimod_compile_and_run, ['NativeRetainedTypeWitness', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeClosedCallback', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['NativeClosedCallbackLib.hs', 'NativeClosedCallbackForward.hs'])], multimod_compile_and_run, ['NativeClosedCallback', '-Werror=unused-imports -fomit-interface-pragmas -fno-write-if-simplified-core ' + config.ghc_th_way_flags])
test('NativeUnsaturatedFamily', extra_files(['NativeUnsaturatedProvider.hs', 'NativeUnsaturatedClient.hs', 'NativePartialSynonym.hs', 'NativeUnsaturatedEta.hs', 'NativeBuiltinTypeFunctions.hs', 'NativeUnsaturatedPattern.hs', 'NativeUnsaturatedReexport.hs', 'NativeStandaloneUnsaturationProvider.hs', 'NativeStandaloneUnsaturationClient.hs']), multimod_compile_and_run, ['NativeUnsaturatedFamily', '-XUnsaturatedTypeFamilies -freduction-depth=8'])
test('NativeMatchableProjection', extra_files(['MatchableEquality.hs', 'MatchableView.hs', 'RetainedCharacters.hs', 'NativeMatchableKindProjection.hs', 'NativeNestedMatchableProjection.hs', 'NativeMatchableMixed.hs']), multimod_compile_and_run, ['NativeMatchableProjection', '-Werror=incomplete-patterns'])
test('NativeLaterMatchability', extra_files(['AnchorReceiver.hs', 'LaterMatchability.hs', 'LaterMatchabilityClient.hs', 'PromotedEndo.hs', 'NativeLaterMatchabilityExtras.hs']), multimod_compile_and_run, ['NativeLaterMatchability', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeSynonymReify', [req_th, req_interp, req_rts_linker, only_ways(['normal']), extra_files(['NativeSynonymReifyProvider.hs', 'NativeSynonymReifyClient.hs'])], multimod_compile, ['NativeSynonymReify', '-v0 -fomit-interface-pragmas ' + config.ghc_th_way_flags])
test('NativeIndexedClassReceiver', extra_files(['IndexedMap.hs', 'IndexedMapClient.hs', 'NativeIndexedClassReceiverLate.hs']), multimod_compile_and_run, ['NativeIndexedClassReceiver', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeUnsaturatedInvisible', extra_files(['InvisibleFamily.hs', 'NativeUnsaturatedInvisibleConsumer.hs']), multimod_compile, ['NativeUnsaturatedInvisible', '-v0 -fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeTypeLambdaEta', extra_files(['NativeTypeLambdaEtaLib.hs', 'NativeTypeLambdaEtaProofs.hs']), multimod_compile_and_run, ['NativeTypeLambdaEta', ''])
test('NativeTypeLambdaQuote', [req_th, req_interp, req_rts_linker, only_ways(['normal']), extra_files(['TypeLambda.hs', 'TypeLambdaQuote.hs', 'NativeTypeLambdaQuoteHelpers.hs', 'NativeTypeLambdaTypedCallbacks.hs', 'NativeTypeLambdaTypedRuntime.hs'])], multimod_compile_and_run, ['NativeTypeLambdaQuote', config.ghc_th_way_flags])
test('NativeTypeLambdaTypeApp', [req_th, req_interp, req_rts_linker, only_ways(['normal']), extra_files(['TypeLambda.hs', 'TypeLambdaArgument.hs', 'NativeTypeLambdaTypeAppCalls.hs'])], multimod_compile_and_run, ['NativeTypeLambdaTypeApp', config.ghc_th_way_flags])
test('NativeScopedSumMatch', extra_files(['NativeScopedSumMatchLeft.hs', 'NativeScopedSumMatchRight.hs', 'NativeScopedSumMatchClient.hs']), multimod_compile, ['NativeScopedSumMatch', '-v0'])
test('NativeScopedSumSignatureReify', [req_th, req_interp, req_rts_linker, only_ways(['normal']), extra_files(['NativeScopedSumSignatureReifyProvider.hs', 'NativeScopedSumSignatureReifyClient.hs'])], multimod_compile_and_run, ['NativeScopedSumSignatureReify', '-fomit-interface-pragmas -fno-write-if-simplified-core ' + config.ghc_th_way_flags])
test('NativeGadtRetainedSum', extra_files(['NativeGadtRetainedSumProvider.hs']), multimod_compile_and_run, ['NativeGadtRetainedSum', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeClosedFamilySum', extra_files(['NativeClosedFamilySumProvider.hs', 'NativeClosedFamilySumChain.hs']), multimod_compile_and_run, ['NativeClosedFamilySum', ''])
test('NativeConstrainedSum', extra_files(['NativeAssociatedSumClass.hs', 'NativeAssociatedSumProvider.hs', 'NativeConstrainedSumProvider.hs']), multimod_compile_and_run, ['NativeConstrainedSum', ''])
test('NativeAssociatedPayloadSum', extra_files(['AssociatedPayloadSum.hs', 'AssociatedPayloadSumClient.hs', 'ComposedPayloadSum.hs', 'ComposedPayloadSumClient.hs']), multimod_compile_and_run, ['NativeAssociatedPayloadSum', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeMonomorphicRetainedProjection', extra_files(['PackedVecLibrary.hs', 'RetainedCharVector.hs', 'RetainedCharLength.hs', 'RetainedCharProjection.hs', 'RetainedCharLocal.hs', 'RetainedCharClient.hs']), multimod_compile_and_run, ['NativeMonomorphicRetainedProjection', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeRetainedSiblingFields', extra_files(['PackedVecLibrary.hs', 'SiblingColumns.hs', 'SiblingColumnsClient.hs', 'SiblingColumnRow.hs', 'TypeLambda.hs']), multimod_compile_and_run, ['NativeRetainedSiblingFields', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeNamedRetainedSiblingFields', extra_files(['PackedVecLibrary.hs', 'NamedSiblingColumns.hs', 'ParamColumns.hs', 'NativeNamedSiblingHelpers.hs', 'NativeNamedSiblingStrict.hs']), multimod_compile_and_run, ['NativeNamedRetainedSiblingFields', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeNamedRetainedRecordReify', req_th, compile, [''])
test('NativeAlternatingBinders', extra_files(['NativeAlternatingBindersProvider.hs', 'NativeAlternatingBindersArrow.hs', 'NativeAlternatingBindersRank.hs', 'NativeAlternatingBindersDomain.hs', 'NativeAlternatingBindersStored.hs']), multimod_compile_and_run, ['NativeAlternatingBinders', ''])
test('NativeRetainedDollar',
     [only_ways(['normal']),
      extra_files(['NativeRetainedDollar.sh', 'NativeRetainedDollar.hs',
                   'NativeRetainedDollarLib.hs', 'NativeRetainedDollarWrong.hs',
                   'NativeRetainedDollarRaw.hs', 'NativeRetainedDollarRawWrong.hs',
                   'NativeRetainedDollarRawLinear.hs'])],
     run_command, ['bash NativeRetainedDollar.sh "{compiler}" "{libdir}"'])
test('NativeLiftedCallback', extra_files(['NativeLiftedCallbackProvider.hs', 'curried-callback/FamilyCallback.hs', 'NativeLiftedCallbackExtra.hs', 'RuntimeOrdering.hs', 'CompareAt.hs', 'CompareOptional.hs']), multimod_compile_and_run, ['NativeLiftedCallback', ''])
test('NativeNamedCallback', extra_files(['PreludeMapLengthSize.hs', 'PreludeZipMapRuntime.hs', 'PreludeZipRuntime.hs', 'NativeNamedCallbackOtherSizes.hs', 'NativeNamedCallbackMeasuredZip.hs']), multimod_compile_and_run, ['NativeNamedCallback', ''])
test('NativeOpaqueCallbackAlias', extra_files(['NativeOpaqueCallbackAliasBridge.hs', 'NativeOpaqueCallbackAliasProvider.hs', 'NativeOpaqueCallbackAliasProof.hs', 'NativeNamedOpaqueCallbackProvider.hs', 'NativeNamedOpaqueCallbackAlias.hs', 'NativeNamedOpaqueCallbackPublic.hs']), multimod_compile_and_run, ['NativeOpaqueCallbackAlias', ''])
test('NativeNamedOpaqueCharacter', extra_files(['CharacterDecision.hs']), multimod_compile, ['NativeNamedOpaqueCharacter', '-v0'])
test('NativeRetainedMatchability', extra_files(['NativeRetainedMatchabilityOrdinary.hs', 'NativeRetainedMatchabilityRetained.hs', 'NativeRetainedMatchabilityDefer.hs']), multimod_compile_and_run, ['NativeRetainedMatchability', ''])
test('NativeRetainedIndexHpc', [omit_ways(ghci_ways), extra_files(['NativeRetainedIndexHpcProvider.hs'])], multimod_compile_and_run, ['NativeRetainedIndexHpc', '-fhpc -package hpc'])
test('NativeTypeLetQuote', [req_th, req_interp, req_rts_linker, only_ways(['normal']), extra_files(['NativeTypeLetQuoteLib.hs'])], multimod_compile_and_run, ['NativeTypeLetQuote', config.ghc_th_way_flags])
test('NativeTypeLet', extra_files(['NativeTypeLetContexts.hs', 'TypeLet.hs', 'PackedVecLibrary.hs', 'NativeTypeLetSignature.hs', 'NativeTypeLetSigned.hs', 'NativeTypeLetPairBindings.hs', 'NativeTypeLetOrdinary.hs', 'NativeTypeLetOperator.hs']), multimod_compile_and_run, ['NativeTypeLet', ''])
test('NativeClosedMatchability', extra_files(['NativeClosedMatchabilityProvider.hs', 'NativeClosedMatchabilityClient.hs']), multimod_compile, ['NativeClosedMatchability', '-v0'])
test('NativeOpenMatchability', extra_files(['../should_compile/T14038.hs', '../../polykinds/T14174a.hs', 'NestedFunctionKind.hs', 'NestedFunctionClient.hs', 'NativeOpenMatchabilityClient.hs', 'NativeOpenMatchabilityCongNat.hs', 'NativeOpenMatchabilityExtra.hs']), multimod_compile, ['NativeOpenMatchability', '-v0'])
test('NativePercentArrow', extra_files(['NativePercentArrowProvider.hs', 'NativePercentArrowOnlyModifiers.hs']), multimod_compile, ['NativePercentArrow', '-v0 -Werror=unrecognised-modifiers'])
test('NativePercentArrowPpr', normal, compile, [''])
test('NativeTypeCase', extra_files(['OpenMapWorker.hs', 'NativeCase.hs', 'NativeNestedCase.hs', 'FamilyCasePayload.hs', 'NativeTypeCaseFallback.hs', 'NativeTypeCaseClient.hs', 'NativeTypeCaseHeadProvider.hs', 'NativeTypeCaseHeads.hs', 'NativeRetainedJoinProvider.hs', 'NativeTypeCaseFieldCompoundKind.hs', 'NativeTypeCaseCompoundKindClient.hs', 'NativeTypeCaseLocalComputedField.hs', 'NativeTypeCaseRetainedField.hs']), multimod_compile_and_run, ['NativeTypeCase', ''])
test('NativeTypeCaseScopedResult', extra_files(['NativeTypeCaseScopedResultDomain.hs', 'NativeTypeCaseScopedResultProvide.hs', 'NativeTypeCaseScopedResultConsume.hs', 'NativeTypeCaseOrderedScopeDomain.hs', 'NativeTypeCaseOrderedScopeProvide.hs', 'NativeTypeCaseOrderedScopeConsume.hs']), multimod_compile_and_run, ['NativeTypeCaseScopedResult', ''])
test('NativeTypeCaseRetainedTh', [req_th, req_interp, req_rts_linker, req_host_target_ghc, only_ways(['normal']), extra_files(['NativeRetainedTH.hs', 'NativeTypeCaseRetainedThProvider.hs', 'NativeTypeCaseRetainedThQuote.hs', 'NativeTypeCaseRetainedThRaw.hs', 'NativeTypeCaseRetainedThSeparate.hs', 'NativeTypeCaseRetainedThChooseAcross.hs', 'NativeTypeCaseRetainedThRenderAcross.hs', 'NativeTypeCaseRetainedConThProvider.hs', 'NativeTypeCaseRetainedConTh.hs'])], multimod_compile_and_run, ['NativeTypeCaseRetainedTh', '-package ghci -package template-haskell -package binary -package bytestring ' + config.ghc_th_way_flags])
test('NativeTHForEach', [req_th, req_interp, req_rts_linker, only_ways(['normal'])],
     compile_and_run, ['-dcore-lint ' + config.ghc_th_way_flags])
test('NativeRetainedConstructorContext', [req_th, req_interp, req_rts_linker, only_ways(['normal']), extra_files(['retained-constructor-context/Provider.hs', 'NativeRetainedConstructorContextPlain.hs'])], multimod_compile_and_run, ['NativeRetainedConstructorContext', '-Werror=incomplete-patterns ' + config.ghc_th_way_flags])
test('NativeNestedRetainedCase', extra_files(['nested-retained-case/Provider.hs', 'NativeNestedRetainedCaseDiagonal.hs']), multimod_compile_and_run, ['NativeNestedRetainedCase', ''])
test('NativeRetainedFunctionRules', extra_files(['RetainedRules.hs', 'RetainedRulesClient.hs', 'CallbackRules.hs', 'VisibleRuleArguments.hs', 'VisibleRuleClient.hs', 'NativeRetainedFunctionRulesCallback.hs', 'NativeRetainedFunctionRulesScopes.hs', 'NativeRetainedFunctionRulesOwner.hs', 'NativeRetainedFunctionRulesOrphan.hs', 'NativeRetainedFunctionRulesAnchored.hs', 'NativeRetainedFunctionRulesUse.hs']), multimod_compile_and_run, ['NativeRetainedFunctionRules', ''])
test('NativeSimplifier', extra_files(['NativeSimplifierProvider.hs', 'NativeSimplifierLocalRec.hs', 'NativeSimplifierLocalRule.hs', 'NativeSimplifierClients.hs', 'NativeSimplifierPackageCase.hs', 'implicit-existential-source/WitnessSchema.hs', 'PackageRules.hs', 'LexicalPackageRules.hs', 'OrphanPackageRules.hs', 'ErasedStream.hs', 'StreamFold.hs']), multimod_compile_and_run, ['NativeSimplifier', ''])
test('NativeCertifiedSplit', extra_files(['PackedVecLibrary.hs', 'CertifiedSplit.hs', 'CertifiedSplitClient.hs']), multimod_compile_and_run, ['NativeCertifiedSplit', '-fwrite-source-equations'])
test('NativeAppUnderRetainedEquality', extra_files(['app-under-retained-equality/Provider.hs', 'NativeAppUnderRetainedEqualityImpred.hs']), multimod_compile_and_run, ['NativeAppUnderRetainedEquality', ''])
test('NativeLinearRetainedPackage', extra_files(['NativeLinearRetainedPackageProvider.hs']), multimod_compile_and_run, ['NativeLinearRetainedPackage', '-Werror=incomplete-patterns'])
test('NativeNamedSplit', extra_files(['NamedSplitClient.hs', 'PackedVecLibrary.hs', 'NativeNamedSplitOpaque.hs', 'NativeNamedSplitAppend.hs', 'NativeNamedSplitAppendQL.hs']), multimod_compile_and_run, ['NativeNamedSplit', ''])
test('NativeDefaultVector', extra_files(['DefaultVector.hs', 'PackedVecLibrary.hs']), multimod_compile_and_run, ['NativeDefaultVector', ''])
test('NativeMixedPackageInterface', extra_files(['ForgetWitness.hs']), multimod_compile_and_run, ['NativeMixedPackageInterface', ''])
test('NativeExistentialInstances', extra_files(['ErasedStream.hs', 'StreamPreview.hs']), multimod_compile_and_run, ['NativeExistentialInstances', ''])
test('NativeExistentialSource', [req_th, req_interp, req_rts_linker, only_ways(['normal']), extra_files(['erased-existential-source/Provider.hs', 'erased-existential-source/OrdinaryPack.hs', 'erased-existential-source/Eliminate.hs', 'erased-existential-source/QuotePack.hs', 'erased-existential-source/TypedQuotePack.hs', 'erased-existential-source/ReifyPack.hs', 'NativeExistentialSourceRuleOwner.hs', 'NativeExistentialSourceNamesake.hs'])], multimod_compile_and_run, ['NativeExistentialSource', config.ghc_th_way_flags])
test('NativeDataFamilyPromotion', extra_files(['data-family-promotion/TupleProvider.hs', 'data-family-promotion/RetainedTuple.hs', 'data-family-promotion/RetainedConstructor.hs', 'NativeDataFamilyTuplePromotion.hs', 'NativeDataFamilyStrictCheck.hs']), multimod_compile_and_run, ['NativeDataFamilyPromotion', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeDataFamilyPrimitiveFields', extra_files(['NativeDataFamilyPrimitiveProvider.hs']),
     multimod_compile_and_run, ['NativeDataFamilyPrimitiveFields', '-dcore-lint -dstg-lint'])
test('NativeRetainedFamilyField',
     [only_ways(['normal']), extra_files(['NativeRetainedFamilyProvider.hs'])],
     makefile_test, ['NativeRetainedFamilyField'])
test('NativeRetainedFamilyResult', extra_files(['NativeRetainedFamilyResultProvider.hs']),
     multimod_compile_and_run, ['NativeRetainedFamilyResult', '-dcore-lint -dstg-lint'])
test('NativeRetainedFamilyClass', extra_files(['NativeRetainedFamilyClassProvider.hs']),
     multimod_compile_and_run, ['NativeRetainedFamilyClass', '-dcore-lint -dstg-lint'])
test('NativeScopedOrphanRule',
     [only_ways(['normal']),
      extra_files(['NativeScopedOrphanRule.sh', 'NativeScopedOrphanProvider.hs'])],
     run_command, ['bash NativeScopedOrphanRule.sh "{compiler}" "{libdir}"'])
test('NativeScopedDictionaryWire', extra_files(['promoted-class/ScopedFamilyMethodProvider.hs', 'NativeScopedDictExportProvider.hs', 'NativeScopedDictImportCheck.hs', 'NativeScopedDictAmbigOk.hs']), multimod_compile_and_run, ['NativeScopedDictionaryWire', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeRetainedFamilyDomain', extra_files(['ConstrainedElements.hs', 'ConstrainedElementsClient.hs', 'ConstrainedFormatClient.hs', 'NativeRetainedFamilyDomainChecks.hs']), multimod_compile_and_run, ['NativeRetainedFamilyDomain', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeConstrainedFamily', [req_th, extra_files(['NativeConstrainedFamilyProvider.hs', 'NativeConstrainedFamilyOrdProvider.hs', 'NativeConstrainedFamilyClient.hs', 'NativePartialFamilyScope.hs', 'NativeImprovedFamilyScope.hs', 'NativeFamilyEquationScope.hs', 'NativeDerivedFamilyScope.hs'])], multimod_compile_and_run, ['NativeConstrainedFamily', '-fomit-interface-pragmas -fno-write-if-simplified-core -Wno-partial-type-signatures'])
test('NativeIndexedForEachCtor', extra_files(['NativeIndexedForEachCtorProvider.hs']), multimod_compile_and_run, ['NativeIndexedForEachCtor', '-Werror=inaccessible-code -Werror=incomplete-patterns'])
test('NativeComposedLetWhere', extra_files(['NativeComposedIsoFields.hs', 'NativeComposedStrictLocal.hs']), multimod_compile_and_run, ['NativeComposedLetWhere', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeComposedIndependent', normal, compile, ['-O2 -Wno-inline-rule-shadowing'])
test('NativeProposal378SyntaxAndFlags', extra_files(['NativeProposal378SyntaxAndFlagsProvider.hs', 'NativeProposal378AliasChecks.hs', 'NativeProposal378NonUnicodeProd.hs', 'NativeProposal378SomeInfix.hs']), multimod_compile_and_run, ['NativeProposal378SyntaxAndFlags', ''])
test('NativeTypeLambdaCaptureU', extra_files(['NativeTypeLambdaCaptureUProvider.hs']), multimod_compile_and_run, ['NativeTypeLambdaCaptureU', ''])
test('NativeRetainedPolyAndInlineGadt', extra_files(['NativeRetainedPolyAndInlineGadtProvider.hs']), multimod_compile_and_run, ['NativeRetainedPolyAndInlineGadt', '-Werror=inaccessible-code -Werror=incomplete-patterns'])
test('NativeRetainedCastSourceCall', extra_files(['NativeRetainedCastSourceCallProvider.hs']), multimod_compile_and_run, ['NativeRetainedCastSourceCall', '-Werror=inaccessible-code -Werror=incomplete-patterns'])
test('NativeLargeElimType', extra_files(['NativeLargeElimTypeProvider.hs', 'NativeLargeElimIndexedProv.hs', 'NativeLargeElimIndexedCli.hs', 'NativeLargeElimIndexedSame.hs']), multimod_compile_and_run, ['NativeLargeElimType', '-Werror=inaccessible-code -Werror=incomplete-patterns'])
test('NativeProposal378Quantifiers', extra_files(['NativeProposal378QuantifiersProvider.hs']), multimod_compile_and_run, ['NativeProposal378Quantifiers', ''])
test('NativeBootSigmaExists', extra_files(['NativeBootSigmaExistsProvider.hs', 'NativeBootSigmaExistsOrdinary.hs']), multimod_compile_and_run, ['NativeBootSigmaExists', ''])
test('NativeAutoNumLiterals', extra_files(['NativeAutoNumLiteralsProvider.hs', 'NativeAutoNumExplicitFam.hs', 'NativeAutoNumMTransProvider.hs', 'NativeAutoNumMTransClient.hs']), multimod_compile_and_run, ['NativeAutoNumLiterals', ''])
test('NativeProposal378PatternsAndT2T', extra_files(['NativeProposal378PatternsAndT2TProvider.hs']), multimod_compile_and_run, ['NativeProposal378PatternsAndT2T', ''])
test('NativeHaskLibInterop', [omit_ways(ghci_ways), extra_files(['HaskLibCore.hs', 'HaskLibProps.hs', 'HaskLibOrdinaryClient.hs', 'HaskLibDependentClient.hs'])], multimod_compile_and_run, ['NativeHaskLibInterop', '-fobject-code'])
test('NativeTotalityReport', omit_ways(ghci_ways), warn_and_run, ['-v0 -ddump-totality -dsuppress-timestamps -Wno-incomplete-patterns -Werror'])
test('NativeRetainedScrutineePoly', extra_files(['NativeRetainedScrutineePolyProvider.hs', 'NativeRetainedScrutineePitaSurface.hs']), multimod_compile_and_run, ['NativeRetainedScrutineePoly', ''])
test('NativeDataHeraldInTypes', extra_files(['NativeDataHeraldInTypesProvider.hs', 'NativeDataHeraldPunsOn.hs', 'NativeDataHeraldNoPunWarnings.hs']), multimod_compile_and_run, ['NativeDataHeraldInTypes', ''])
test('NativeMutualLargeElimData', extra_files(['NativeMutualLargeElimDataProvider.hs']), multimod_compile_and_run, ['NativeMutualLargeElimData', '-Werror=inaccessible-code -Werror=incomplete-patterns'])
test('NativeJointLargeElim',
     extra_files(['NativeJointLargeElimProvider.hs', 'NativeJointLargeElimProviderReordered.hs']),
     multimod_compile_and_run, ['NativeJointLargeElim', '-XGHC2024 -O0 -dcore-lint -dstg-lint'])
test('NativeJointLargeElimO2',
     extra_files(['NativeJointLargeElim.hs', 'NativeJointLargeElimProvider.hs', 'NativeJointLargeElimProviderReordered.hs']),
     multimod_compile_and_run, ['NativeJointLargeElim', '-XGHC2024 -O2 -dcore-lint -dstg-lint'])
test('NativeParamDependentRecordUpdate', extra_files(['NativeParamDependentRecordUpdateProvider.hs', 'NativeParamDependentRecordUpdateOrd.hs']), multimod_compile_and_run, ['NativeParamDependentRecordUpdate', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeDepFunUnfolding', extra_files(['NativeDepFunUnfoldingProvider.hs', 'NativeDepFunUnfoldingDepClient.hs']), multimod_compile_and_run, ['NativeDepFunUnfolding', '-funfolding-use-threshold=1500'])
test('NativeHomogeneousGadtBinders', [req_host_target_ghc, extra_run_opts(f'"{config.libdir}"'), only_ways(['normal']), extra_files(['NativeHomogeneousGadtBindersTarget.hs'])], multimod_compile_and_run, ['NativeHomogeneousGadtBinders', '-package ghc'])
test('NativeUnboxedTupleAndCharPrim', extra_files(['NativeUnboxedTupleAndCharPrimProvider.hs', 'NativeUnboxedTupleNoPuns.hs']), multimod_compile_and_run, ['NativeUnboxedTupleAndCharPrim', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativePromotedUnboxedSumIface',
     [req_host_target_ghc, req_th, req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['promoted-unboxed-sum'])],
     makefile_test, ['NativePromotedUnboxedSumIface'])
test('NativeDataFamilyNewtypeExistential', extra_files(['NativeDataFamilyNewtypeExistentialProvider.hs']), multimod_compile_and_run, ['NativeDataFamilyNewtypeExistential', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeStandaloneConstrainedFamily', extra_files(['NativeStandaloneConstrainedFamilyProvider.hs']), multimod_compile_and_run, ['NativeStandaloneConstrainedFamily', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeTypeCaseDotSections', extra_files(['NativeTypeCaseDotSectionsProvider.hs']), multimod_compile_and_run, ['NativeTypeCaseDotSections', '-fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeAbsurdForEachCoverage', normal, compile_and_run, ['-Wall -Werror'])
test('NativeDependentCaseRefutedBranch', normal, compile_and_run, [''])
test('NativeNestedRetainedCoverage', normal, compile_and_run, [''])
test('NativeRetainedFinalBang', normal, compile_and_run, ['-Werror=incomplete-patterns'])
test('NativeRetainedNewtypeBang', normal, compile_and_run, ['-Werror=incomplete-patterns'])
test('NativeRetainedNewtypeStrict', normal, compile_and_run, ['-Werror=incomplete-patterns -fno-zap-coercions -fno-erase-total-proofs'])
test('NativeRetainedRankNBang', normal, compile_and_run, ['-Werror=incomplete-patterns'])
test('NativeMixedIndexedFields', extra_ways(['optasm']), compile_and_run, ['-Werror=incomplete-patterns'])
test('NativeMixedIndexedNewtype', extra_ways(['optasm']), compile_and_run, ['-Werror=incomplete-patterns'])
test('NativeMixedRetainedWitness', extra_ways(['optasm']), compile_and_run, ['-Werror=incomplete-patterns'])
test('NativeRetainedLinearBang', extra_files(['NativeRetainedLinearBangProvider.hs']),
     multimod_compile_and_run, ['NativeRetainedLinearBang', '-v0 -Werror=incomplete-patterns'])
test('NativeStrictImportedIndexed',
     extra_files(['NativeStrictImportedIndexedProvider.hs', 'NativeStrictImportedIndexedMatch.hs']),
     multimod_compile_and_run, ['NativeStrictImportedIndexed', '-Werror=incomplete-patterns -dcore-lint -dstg-lint'])
test('NativeLinearForEachAndExtendedLet', extra_files(['NativeLinearForEachAndExtendedLetProvider.hs', 'NativeStandaloneExtendedLet.hs']), multimod_compile_and_run, ['NativeLinearForEachAndExtendedLet', ''])
test('NativeDependentCompose', [omit_ways(ghci_ways), extra_files(['NativeDepComposeLib.hs', 'NativeDepComposeH2010.hs', 'NativeDepComposeImpredicative.hs', 'NativeDepComposeListDefs.hs', 'NativeDepComposeSymUnsatOk.hs'])], multimod_compile_and_run, ['NativeDependentCompose', '-fobject-code'])
test('NativeVoidAbsurdOpenEq', extra_files(['NativeVoidAbsurdOpenEqProvider.hs']), multimod_compile_and_run, ['NativeVoidAbsurdOpenEq', '-Wall -Werror'])
test('NativeTypeLambda', extra_files(['TypeLambda.hs', 'TypeLambdaClient.hs', 'SchemaColumns.hs', 'NativeTypeLambdaScope.hs', 'NativeTypeLambdaFormation.hs', 'NativeTypeLambdaOrdinary.hs']), multimod_compile_and_run, ['NativeTypeLambda', '-DANNOTATION'])
test('NativeLocalOpenRun', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['NativeLocalOpenProducer.hs', 'NativeLocalOpenDerived.hs', 'LocalInstance.hs', 'LocalAssociated.hs', 'LocalDataFamily.hs', 'IndependentFamily.hs', 'LocalAliasField.hs'])], multimod_compile_and_run, ['NativeLocalOpenRun', config.ghc_th_way_flags])
test('NativeOpenInstalledMapRun', [omit_ways(ghci_ways), extra_files(['PreludeMapSource.hs', 'PreludeMapProof.hs', 'PreludeFilterSource.hs', 'PreludeFilterProof.hs', 'PreludeFilterLengthProof.hs', 'PreludeFilterRuntime.hs', 'PreludeFilterDecider.hs', 'PreludeFilterAppendProof.hs', 'PreludeFilterAppendRuntime.hs', 'PreludeAppendLengthSource.hs', 'PreludeMapLengthSize.hs', 'PreludeMapLengthSource.hs', 'PreludeMapLengthProof.hs', 'NativeRetainedSourceOperand.hs'])], multimod_compile_and_run, ['NativeOpenInstalledMapRun', '-O1'])
test('NativeSameModuleClosedEvalRun', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['NativeSameModuleClosedEval.hs'])], multimod_compile_and_run, ['NativeSameModuleClosedEval', config.ghc_th_way_flags])
test('NativeVarOnlyLargeElim', normal, compile_and_run, [''])

test('PromotedConCallbackTypeApp', normal, compile_and_run, [''])
test('NativeSynonymRetainedArg', normal, compile_and_run, [''])
test('NativeOptInRuntimeRepDisplay', normal, ghci_script, ['NativeOptInRuntimeRepDisplay.script'])
test('NativeForallTypeArgument', normal, compile_and_run, [''])
test('NativeReversedImplicitOrder', normal, compile_and_run, [''])
test('NativeInvisibleFromResult', normal, compile_and_run, [''])
test('NativeTermSomeExists', normal, compile_and_run, [''])
test('NativeOpaqueIntField', [extra_files(['NativeOpaqueIntFieldProvider.hs'])], multimod_compile_and_run, ['NativeOpaqueIntField', ''])
test('NativeEtaReducedSeq', normal, compile_and_run, ['-fpedantic-bottoms'])
test('NativeEtaReducedSeqCertified', normal, compile_and_run, ['-fpedantic-bottoms'])
test('NativeSumLargeElimPayload', normal, compile_and_run, [''])
test('NativeClosedLargeElimCallback',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['NativeClosedLargeElimCallbackProv.hs'])],
     multimod_compile_and_run, ['NativeClosedLargeElimCallback', config.ghc_th_way_flags])
test('NativeClosedCallDependencyCode',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['NativeClosedCallDependencyCodeProv.hs'])],
     multimod_compile_and_run, ['NativeClosedCallDependencyCode', ''])
test('NativeClosedCallPartialTable',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['NativeClosedCallPartialTableProv.hs'])],
     multimod_compile_and_run, ['NativeClosedCallPartialTable', ''])
test('NativeLargeElimPartialExport', extra_files(['NativeLargeElimPartialExportProv.hs']),
     multimod_compile_and_run, ['NativeLargeElimPartialExport', ''])
test('NativeRetainedFieldPatternWrappers', normal, compile_and_run, [''])
test('NativeLargeElimOwnTypeField', normal, compile_and_run, [''])
test('NativeTypeRepFamilyArgument', normal, compile_and_run, [''])
test('NativeUnannotatedForeachUnderForall', normal, compile_and_run, [''])
test('NativeForEachForallOrNothing', normal, compile_and_run, [''])
test('NativeIntLiterals', normal, compile_and_run, [''])
test('NativeSpecConstrTopIndex', [omit_ways(ghci_ways)], compile_and_run, ['-O2 -dcore-lint'])
test('NativeRetainedFieldOrder', normal, compile_and_run, ['-dcore-lint'])
test('NativeRetainedFieldOrderMod',
     [omit_ways(ghci_ways), extra_files(['NativeRetainedFieldOrderProv.hs'])],
     multimod_compile_and_run, ['NativeRetainedFieldOrderMod', '-O2 -dcore-lint'])
test('NativeClosedCallNoCodeObjects',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['NativeClosedCallDependencyCode.hs', 'NativeClosedCallDependencyCodeProv.hs'])],
     makefile_test, ['NativeClosedCallNoCodeObjects'])
test('NativeIntLiteralDisplay', normal, ghci_script, ['NativeIntLiteralDisplay.script'])
test('NativeInterleavedForEachForall', normal, compile_and_run, [''])
test('NativeExistsExplicitList', normal, compile_and_run, [''])
test('NativeUserGuideSnippets', normal, compile_and_run, [''])
test('NativeRetainedNestedList', normal, compile_and_run, ['-dcore-lint'])
test('NativeRetainedNestedListO2', [omit_ways(ghci_ways), extra_files(['NativeRetainedNestedList.hs'])], multimod_compile_and_run, ['NativeRetainedNestedList', '-O2 -dcore-lint'])
test('NativePromotedPayloadAnywhere',
     [omit_ways(ghci_ways), extra_files(['NativePromotedPayloadAnywhereProv.hs'])],
     multimod_compile_and_run, ['NativePromotedPayloadAnywhere', '-O2 -dcore-lint'])
test('NativePromotedPayloadAnywhereO0',
     [omit_ways(ghci_ways), extra_files(['NativePromotedPayloadAnywhere.hs', 'NativePromotedPayloadAnywhereProv.hs'])],
     multimod_compile_and_run, ['NativePromotedPayloadAnywhere', '-dcore-lint'])
test('NativeRetainedGivenSourceImported',
     [omit_ways(ghci_ways), extra_files(['NativeRetainedPolyAndInlineGadtProvider.hs'])],
     multimod_compile_and_run, ['NativeRetainedGivenSourceImported', '-O2 -dcore-lint'])
test('NativeRetainedRecordPayloadAnywhere', normal, compile_and_run, ['-dcore-lint'])
test('NativeCertifiedCallCase', normal, compile_and_run, ['-dcore-lint'])
test('NativeCertifiedCallCaseImported', extra_files(['NativeCertifiedCallCaseProv.hs']), multimod_compile_and_run, ['NativeCertifiedCallCaseImported', '-dcore-lint'])
test('NativeExistsPatSynArg', normal, compile_and_run, [''])
test('NativeExistsQualifiedPack', normal, compile_and_run, [''])
test('NativeExistsQualifiedPackDeep', normal, compile_and_run, [''])
test('NativeExistsQualifiedOpen', normal, compile_and_run, ['-O2 -dcore-lint -dstg-lint'])
test('NativeExistsQualifiedOpenQL', normal, compile_and_run, ['-O2 -dcore-lint -dstg-lint'])
test('NativeExistsLazyProductLet', normal, compile_and_run, ['-dcore-lint -dstg-lint'])
test('NativeExistsPrimitiveRange', normal, compile_and_run,
     ['-O2 -dcore-lint -dstg-lint'])
test('NativeExistsTierB', extra_files(['NativeExistsTierBProv.hs']),
     multimod_compile_and_run, ['NativeExistsTierB', '-O2 -dcore-lint -dstg-lint'])
test('NativeLocalLowerTypeSynonym', normal, compile_and_run, [''])
test('NativeExistsInferredResult', normal, compile_and_run, [''])
test('NativeWhereTypeDecls', normal, compile_and_run, [''])
test('NativeTypeLetParamSynonym', normal, compile_and_run, [''])

# See Note [Exporting function bodies] in GHC.Tc.Gen.SourceTable.
test('NativeBodyExportClosed',
     [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['NativeBodyExportClosedProv.hs'])],
     multimod_compile_and_run, ['NativeBodyExportClosed', config.ghc_th_way_flags])
# A port of the Hasochism programs by Jakob Bruenker. See the test header.
test('HasochismDependent', normal, compile_and_run, ['-dcore-lint'])
test('HasochismOrderedMerge',
     [only_ways(['normal']), extra_files(['HasochismOrderedList.hs'])],
     makefile_test, ['HasochismOrderedMerge'])
test('NativeInvisRetainedRequiredArg', normal, compile_and_run, ['-dcore-lint'])
test('NativeTableLocalInstanceVec', normal, compile_and_run, ['-dcore-lint'])
test('NativeTableLocalInstanceIncoherent', normal, compile_and_run, [''])
test('NativeTableLocalInstance', normal, compile_and_run, ['-dcore-lint'])
test('NativeTableLocalInstanceSuper', normal, compile_and_run, ['-dcore-lint'])
test('RetainedFieldEqRun', extra_files(['RetainedFieldEqLib.hs']), multimod_compile_and_run, ['RetainedFieldEqRun', '-dcore-lint'])
test('RetainedFieldEqRunO1', extra_files(['RetainedFieldEqLib.hs', 'RetainedFieldEqRun.hs']), multimod_compile_and_run, ['RetainedFieldEqRun', '-O1 -dcore-lint'])
test('NativeErasedKindAfterIndex', normal, compile_and_run, ['-dcore-lint'])
test('NativeErasedKindAfterIndexO2', [extra_files(['NativeErasedKindAfterIndex.hs'])], multimod_compile_and_run, ['NativeErasedKindAfterIndex', '-O2 -dcore-lint'])
test('NativeErasedKindAfterIndexCon', normal, compile_and_run, ['-dcore-lint'])
test('NativeClosedCallInt', normal, compile_and_run, ['-dcore-lint'])
test('RetainedFieldTeleReify', [req_th, req_interp, req_rts_linker, only_ways(['normal']), extra_files(['RetainedFieldTeleReifyLib.hs'])], multimod_compile_and_run, ['RetainedFieldTeleReify', '-dcore-lint ' + config.ghc_th_way_flags])
test('NativeDepCaseKindDependentRun', normal, compile_and_run, ['-dcore-lint'])
test('NativeDepCaseKindDependentCon', normal, compile_and_run, ['-dcore-lint'])
test('RetainedConInstApi', [req_host_target_ghc, extra_run_opts(f'"{config.libdir}"'), only_ways(['normal']), extra_files(['RetainedConInstTarget.hs'])], compile_and_run, ['-package ghc'])
test('NativeReflectAccumLit', extra_files(['NativeReflectAccumLit.hs']), multimod_compile_and_run, ['NativeReflectAccumLitMain', '-dcore-lint'])
test('NativeReflectAccumLitO2', extra_files(['NativeReflectAccumLit.hs', 'NativeReflectAccumLitMain.hs']), multimod_compile_and_run, ['NativeReflectAccumLitMain', '-O2 -dcore-lint'])
test('NativeTypeCaseMissingCatchAllRun', normal, compile_and_run, [''])
test('NativeLazyRetainedBetaStrict', normal, compile_and_run, ['-dcore-lint'])
test('RetainedLazyPrefixContext', normal, compile_and_run, ['-dcore-lint -dstg-lint'])
test('StrictRetainedConRun', normal, compile_and_run, ['-O0 -dcore-lint'])
test('StrictRetainedConRunO2', [extra_files(['StrictRetainedConRun.hs'])], multimod_compile_and_run, ['StrictRetainedConRun', '-O2 -dcore-lint'])
test('UnpackRetainedCon', [extra_files(['UnpackRetainedConDefs.hs'])], multimod_compile_and_run, ['UnpackRetainedCon', '-O2 -dcore-lint -dstg-lint -Werror=unusable-unpack-pragmas'])
test('UnpackRetainedNewtype', extra_files(['UnpackRetainedNewtypeProvider.hs']),
     multimod_compile_and_run,
     ['UnpackRetainedNewtype', '-O2 -dcore-lint -dstg-lint -Werror=unusable-unpack-pragmas'])
test('UnpackRetainedTelescope',
     [only_ways(['normal']), extra_files(['UnpackRetainedTelescopeProvider.hs'])],
     makefile_test, ['UnpackRetainedTelescope'])
test('UnpackRetainedWitness',
     [only_ways(['normal']), extra_files(['UnpackRetainedWitnessProvider.hs',
                                        'UnpackRetainedWitnessLazy.hs'])],
     makefile_test, ['UnpackRetainedWitness'])
test('RetainedNonAtomicListRun', normal, compile_and_run, ['-O1 -dcore-lint -dstg-lint'])
test('RetainedNonAtomicListRunO2', [extra_files(['RetainedNonAtomicListRun.hs'])], multimod_compile_and_run, ['RetainedNonAtomicListRun', '-O2 -dcore-lint -dstg-lint'])
test('DataFamilyDepMatch', normal, compile_and_run, ['-O2 -dcore-lint -dstg-lint'])
test('NativePromoteClassConstraint', extra_files(['NativePromoteClassConstraintProvider.hs']), multimod_compile_and_run, ['NativePromoteClassConstraint', '-dcore-lint'])
test('NativePromoteClassConstraintO1', extra_files(['NativePromoteClassConstraintProvider.hs', 'NativePromoteClassConstraint.hs']), multimod_compile_and_run, ['NativePromoteClassConstraint', '-O1 -dcore-lint'])
test('PatSynVisForAllRun',
     [extra_files(['PatSynVisForAllLib.hs'])],
     multimod_compile_and_run, ['PatSynVisForAllRun', '-O0 -dcore-lint -dstg-lint'])
test('PatSynVisForAllRunO2',
     [extra_files(['PatSynVisForAllLib.hs', 'PatSynVisForAllRun.hs'])],
     multimod_compile_and_run, ['PatSynVisForAllRun', '-O2 -dcore-lint -dstg-lint'])
test('PatSynVisForAllTh',
     [req_th, req_interp, req_rts_linker, only_ways(['normal']), extra_files(['PatSynVisForAllThLib.hs'])],
     multimod_compile_and_run, ['PatSynVisForAllTh', '-dcore-lint ' + config.ghc_th_way_flags])
test('PatSynInterleaved',
     [req_host_target_ghc, only_ways(['normal']), extra_files(['PatSynInterleavedLib.hs'])],
     makefile_test, ['PatSynInterleaved'])
test('DependentPromotedLiteralsRun', [only_ways(['normal'])], compile_and_run, ['-O2 -dcore-lint'])
test('NativeOpenPrimitiveReadback', extra_files(['NativeOpenPrimitiveReadbackProvider.hs']),
     multimod_compile_and_run,
     ['NativeOpenPrimitiveReadback', '-XGHC2024 -O0 -dcore-lint -dstg-lint'])
test('NativeOpenPrimitiveReadbackO2',
     [extra_files(['NativeOpenPrimitiveReadback.hs', 'NativeOpenPrimitiveReadbackProvider.hs']),
      use_specs({'stdout': 'NativeOpenPrimitiveReadback.stdout'})],
     multimod_compile_and_run,
     ['NativeOpenPrimitiveReadback', '-XGHC2024 -O2 -dcore-lint -dstg-lint -fomit-interface-pragmas -fno-write-if-simplified-core'])
test('VisibleClassVariables', extra_files(['VisibleClassVariablesProvider.hs']), multimod_compile_and_run, ['VisibleClassVariables', '-dcore-lint'])
test('VisibleClassVariablesO2', extra_files(['VisibleClassVariablesProvider.hs', 'VisibleClassVariables.hs']), multimod_compile_and_run, ['VisibleClassVariables', '-O2 -dcore-lint -dstg-lint'])
test('VisibleClassVarsPolyMix', extra_files(['VisibleClassVarsPolyMixProvider.hs']), multimod_compile_and_run, ['VisibleClassVarsPolyMix', '-dcore-lint'])
test('VisibleClassVarsRhsScope', extra_files(['VisibleClassVarsRhsScopeNoStv.hs']), multimod_compile_and_run, ['VisibleClassVarsRhsScope', '-dcore-lint'])
test('VisibleClassVarsDeriveAnyClass', normal, compile_and_run, ['-dcore-lint'])
test('DependentConTeleC1Run', [extra_files(['DependentConTeleC1Lib.hs'])], multimod_compile_and_run, ['DependentConTeleC1Run', '-O0 -dcore-lint -dstg-lint'])
test('DependentConTeleC1RunO2', [extra_files(['DependentConTeleC1Lib.hs', 'DependentConTeleC1Run.hs'])], multimod_compile_and_run, ['DependentConTeleC1Run', '-O2 -dcore-lint -dstg-lint'])
test('LateConstructorResult',
     [only_ways(['normal']), extra_files(['LateConstructorResultTypes.hs'])],
     makefile_test, ['LateConstructorResult'])
test('RetainedResultTransport',
     [only_ways(['normal']), extra_files(['RetainedResultTransportTypes.hs'])],
     makefile_test, ['RetainedResultTransport'])
test('RetainedResultTransportO2', normal, compile_and_run, ['-O2 -dcore-lint -dstg-lint'])
test('RetainedArrowRecordImport',
     [only_ways(['normal']), extra_files(['RetainedArrowRecordTypes.hs'])],
     makefile_test, ['RetainedArrowRecordImport'])
test('RetainedMixedRecordImport',
     [only_ways(['normal']), extra_files(['RetainedMixedRecordTypes.hs'])],
     makefile_test, ['RetainedMixedRecordImport'])
test('NativePromoteClassPoly', extra_files(['NativePromoteClassPolyProvider.hs']), multimod_compile_and_run, ['NativePromoteClassPoly', '-O0 -dcore-lint -dstg-lint'])
test('NativePromoteClassPolyO2', extra_files(['NativePromoteClassPolyProvider.hs', 'NativePromoteClassPoly.hs']), multimod_compile_and_run, ['NativePromoteClassPoly', '-O2 -dcore-lint -dstg-lint'])
test('NativePromotedClassHeader', extra_files(['NativePromotedClassHeaderProvider.hs']), multimod_compile_and_run, ['NativePromotedClassHeader', '-O0 -dcore-lint -dstg-lint'])
test('NativePromotedClassHeaderO2', extra_files(['NativePromotedClassHeaderProvider.hs', 'NativePromotedClassHeader.hs']), multimod_compile_and_run, ['NativePromotedClassHeader', '-O2 -dcore-lint -dstg-lint'])
test('NativeScopedRequiredHeader',
     extra_files(['NativeScopedRequiredHeaderProvider.hs']),
     multimod_compile_and_run, ['NativeScopedRequiredHeader', '-O0 -dcore-lint -dstg-lint'])
test('NativeScopedRequiredHeaderO2',
     [extra_files(['NativeScopedRequiredHeader.hs', 'NativeScopedRequiredHeaderProvider.hs']),
      use_specs({'stdout': 'NativeScopedRequiredHeader.stdout'})],
     multimod_compile_and_run,
     ['NativeScopedRequiredHeader', '-O2 -dcore-lint -dstg-lint -fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeScopedRigidHeader',
     extra_files(['NativeScopedRigidHeaderProvider.hs']),
     multimod_compile_and_run, ['NativeScopedRigidHeader', '-O0 -dcore-lint -dstg-lint'])
test('NativeScopedRigidHeaderO2',
     [extra_files(['NativeScopedRigidHeader.hs', 'NativeScopedRigidHeaderProvider.hs']),
      use_specs({'stdout': 'NativeScopedRigidHeader.stdout'})],
     multimod_compile_and_run,
     ['NativeScopedRigidHeader', '-O2 -dcore-lint -dstg-lint -fomit-interface-pragmas -fno-write-if-simplified-core'])
test('DataFamGadtGuards', normal, compile_and_run, ['-O2 -dcore-lint -dstg-lint'])
test('DepFunUninterpRetained', normal, compile_and_run, ['-O2 -dcore-lint -dstg-lint'])
test('TotalityProofErasureRun', [only_ways(['normal'])], compile_and_run, ['-O2 -dcore-lint -dstg-lint -dcmm-lint'])
test('UnpackRetainedRecord', [extra_files(['UnpackRetainedRecordDefs.hs'])], multimod_compile_and_run, ['UnpackRetainedRecord', '-O2 -funbox-small-strict-fields -dcore-lint -dstg-lint'])
test('UnpackRetainedRecordO0', [extra_files(['UnpackRetainedRecordDefs.hs', 'UnpackRetainedRecord.hs'])], multimod_compile_and_run, ['UnpackRetainedRecord', '-O0 -dcore-lint -dstg-lint'])
test('WorkWrapRetainedConstructor', [only_ways(['normal'])], compile_and_run, ['-O2 -dcore-lint -dstg-lint'])
test('ErasedBinderScope', normal, compile_and_run, ['-dcore-lint'])
test('ReboundRecordDot', normal, compile_and_run, ['-dcore-lint'])
test('UpdateWitnessDot', normal, compile_and_run, ['-dcore-lint'])
test('CustomHasFieldDot', normal, compile_and_run, ['-dcore-lint'])
test('LinearDepCase', normal, compile_and_run, ['-dcore-lint'])
test('RetainedPatSoundness', normal, compile_and_run, ['-dcore-lint'])
test('TotalityEraseProofFlag', [only_ways(['normal'])], compile_and_run, ['-O2 -fno-erase-total-proofs -dcore-lint -dstg-lint'])
test('TotalityWarnNoCodegen', [only_ways(['normal'])], compile_and_run, ['-O2 -Wnon-total-bindings -dcore-lint -dstg-lint'])
test('TypeReflectionFunMatchability', [only_ways(['normal'])], compile_and_run, ['-dcore-lint'])

test('NativePromotedSugar',
     [only_ways(['normal']), extra_files(['NativePromotedSugarTerms.hs'])],
     multimod_compile_and_run, ['NativePromotedSugar', '-O0 -dcore-lint -dstg-lint'])
test('NativePromotedSugarRebindable', [only_ways(['normal'])], compile_and_run,
     ['-O0 -dcore-lint -dstg-lint'])

test('NativePromotedRanges',
     [only_ways(['normal']), extra_files(['NativePromotedListSugarTerms.hs'])],
     multimod_compile_and_run, ['NativePromotedRanges', '-O0 -dcore-lint -dstg-lint'])
test('NativePromotedComprehensions',
     [only_ways(['normal']), extra_files(['NativePromotedListSugarTerms.hs'])],
     multimod_compile_and_run, ['NativePromotedComprehensions', '-O0 -dcore-lint -dstg-lint'])
test('NativeOpenCharReadback', extra_files(['NativeOpenCharReadbackProvider.hs']),
     multimod_compile_and_run, ['NativeOpenCharReadback', '-XGHC2024 -O0 -dcore-lint -dstg-lint'])
test('NativeOpenCharReadbackO2',
     [extra_files(['NativeOpenCharReadback.hs', 'NativeOpenCharReadbackProvider.hs']),
      use_specs({'stdout': 'NativeOpenCharReadback.stdout'})],
     multimod_compile_and_run,
     ['NativeOpenCharReadback', '-XGHC2024 -O2 -dcore-lint -dstg-lint -fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeNegativeNumeral',
     [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['SignedNumeral.hs'])],
     multimod_compile_and_run, ['NativeNegativeNumeral', config.ghc_th_way_flags + ' -dcore-lint -dstg-lint'])

test('NativeLocalTypeableMethods', normal, compile_and_run, ['-dcore-lint -dstg-lint'])
test('NativeLocalTypeableOrdinary', normal, compile_and_run, ['-dcore-lint -dstg-lint'])
test('CorePrepRetainedCoerceArg', [only_ways(['normal'])], compile_and_run,
     ['-O0 -dcore-lint -dstg-lint'])
test('CorePrepRetainedCoerceArgO2',
     [only_ways(['normal']), extra_files(['CorePrepRetainedCoerceArg.hs']),
      use_specs({'stdout': 'CorePrepRetainedCoerceArg.stdout'})],
     multimod_compile_and_run, ['CorePrepRetainedCoerceArg', '-O2 -dcore-lint -dstg-lint'])

test('SizedMergeSort', [only_ways(['normal'])], compile_and_run,
     ['-O0 -dcore-lint -dstg-lint -dcmm-lint -package ghc-experimental'])
test('SizedMergeSortO2',
     [only_ways(['normal']), extra_files(['SizedMergeSort.hs']),
      use_specs({'stdout': 'SizedMergeSort.stdout'})],
     multimod_compile_and_run,
     ['SizedMergeSort', '-O2 -dcore-lint -dstg-lint -dcmm-lint -package ghc-experimental'])
test('SizedRoseTree', [only_ways(['normal'])], compile_and_run,
     ['-O0 -dcore-lint -dstg-lint -dcmm-lint -package ghc-experimental'])
test('SizedRoseTreeO2',
     [only_ways(['normal']), extra_files(['SizedRoseTree.hs']),
      use_specs({'stdout': 'SizedRoseTree.stdout'})],
     multimod_compile_and_run,
     ['SizedRoseTree', '-O2 -dcore-lint -dstg-lint -dcmm-lint -package ghc-experimental'])
test('SizedFibs', [only_ways(['normal'])], compile_and_run,
     ['-O0 -dcore-lint -dstg-lint -dcmm-lint -package ghc-experimental'])
test('SizedFibsO2',
     [only_ways(['normal']), extra_files(['SizedFibs.hs']),
      use_specs({'stdout': 'SizedFibs.stdout'})],
     multimod_compile_and_run,
     ['SizedFibs', '-O2 -dcore-lint -dstg-lint -dcmm-lint -package ghc-experimental'])
test('SizedFilterStep', [only_ways(['normal'])], compile_and_run,
     ['-O0 -dcore-lint -dstg-lint -dcmm-lint -package ghc-experimental'])
test('SizedFilterStepO2',
     [only_ways(['normal']), extra_files(['SizedFilterStep.hs']),
      use_specs({'stdout': 'SizedFilterStep.stdout'})],
     multimod_compile_and_run,
     ['SizedFilterStep', '-O2 -dcore-lint -dstg-lint -dcmm-lint -package ghc-experimental'])
test('SizedSubtyping', [only_ways(['normal'])], compile_and_run,
     ['-O0 -dcore-lint -dstg-lint -dcmm-lint -Werror=incomplete-patterns -package ghc-experimental'])
test('SizedSubtypingO2',
     [only_ways(['normal']), extra_files(['SizedSubtyping.hs']),
      use_specs({'stdout': 'SizedSubtyping.stdout'})],
     multimod_compile_and_run,
     ['SizedSubtyping', '-O2 -dcore-lint -dstg-lint -dcmm-lint -Werror=incomplete-patterns -package ghc-experimental'])
test('SizedImplicitSub', [only_ways(['normal'])], compile_and_run,
     ['-O0 -dcore-lint -dstg-lint -dcmm-lint -package ghc-experimental'])
test('SizedImplicitSubO2',
     [only_ways(['normal']), extra_files(['SizedImplicitSub.hs']),
      use_specs({'stdout': 'SizedImplicitSub.stdout'})],
     multimod_compile_and_run,
     ['SizedImplicitSub', '-O2 -dcore-lint -dstg-lint -dcmm-lint -package ghc-experimental'])
test('SizedExtInductive', [only_ways(['normal'])], compile_and_run,
     ['-O0 -dcore-lint -dstg-lint -dcmm-lint -Werror=incomplete-patterns -package ghc-experimental'])
test('SizedExtInductiveO2',
     [only_ways(['normal']), extra_files(['SizedExtInductive.hs']),
      use_specs({'stdout': 'SizedExtInductive.stdout'})],
     multimod_compile_and_run,
     ['SizedExtInductive', '-O2 -dcore-lint -dstg-lint -dcmm-lint -Werror=incomplete-patterns -package ghc-experimental'])
test('SizedExtCoinductive', [only_ways(['normal'])], compile_and_run,
     ['-O0 -dcore-lint -dstg-lint -dcmm-lint -package ghc-experimental'])
test('SizedExtCoinductiveO2',
     [only_ways(['normal']), extra_files(['SizedExtCoinductive.hs']),
      use_specs({'stdout': 'SizedExtCoinductive.stdout'})],
     multimod_compile_and_run,
     ['SizedExtCoinductive', '-O2 -dcore-lint -dstg-lint -dcmm-lint -package ghc-experimental'])
test('SystemDEModeNames', extra_files(['SystemDEModeNamesProvider.hs']),
     multimod_compile_and_run, ['SystemDEModeNames', '-dcore-lint -dstg-lint'])
test('SystemDEModeNamesNative',
     [extra_files(['SystemDEModeNames.hs', 'SystemDEModeNamesProvider.hs']),
      use_specs({'stdout': 'SystemDEModeNames.stdout'})],
     multimod_compile_and_run,
     ['SystemDEModeNames', '-XDependentTypes -dcore-lint -dstg-lint'])
test('SystemDEProgrammatic',
     extra_files(['SystemDEProgrammaticProvider.hs', 'SystemDEProgrammaticShadow.hs',
                  'SystemDEProgrammaticOff.hs']),
     multimod_compile_and_run,
     ['SystemDEProgrammatic', '-Werror=unrecognised-modifiers -dcore-lint -dstg-lint'])
test('SystemDELogicalBool', extra_files(['SystemDELogicalBoolProvider.hs']),
     multimod_compile_and_run, ['SystemDELogicalBool', '-O1 -dcore-lint -dstg-lint'])

test('LogicalPackageLint',
     [only_ways(['normal']),
      extra_files(['LogicalPackageLint.sh'])],
     run_command, ['bash LogicalPackageLint.sh "{compiler}" "{libdir}"'])
test('LogicalFloatedConstants',
     [only_ways(['normal']), extra_files(['LogicalFloatedConstants.sh'])],
     run_command, ['bash LogicalFloatedConstants.sh "{compiler}" "{libdir}"'])
test('LogicalNewtypeResults',
     [only_ways(['normal']), extra_files(['LogicalNewtypeResults.sh'])],
     run_command, ['bash LogicalNewtypeResults.sh "{compiler}" "{libdir}"'])
test('LogicalFloatOut', [only_ways(['normal'])], compile_and_run, ['-O2 -dcore-lint -dstg-lint'])
test('LogicalInstalledCertificates',
     [only_ways(['normal']), extra_files(['LogicalInstalledCertificates.sh'])],
     run_command, ['bash LogicalInstalledCertificates.sh "{compiler}" "{libdir}"'])
test('LogicalTotalVerdictFail',
     [only_ways(['normal']), extra_files(['LogicalTotalVerdictFail.sh'])],
     run_command, ['bash LogicalTotalVerdictFail.sh "{compiler}" "{libdir}"'])
test('LogicalStaleOneShot',
     [only_ways(['normal']), extra_files(['LogicalStaleOneShot.sh'])],
     run_command, ['bash LogicalStaleOneShot.sh "{compiler}" "{libdir}"'])
test('LogicalRetainedEnum',
     [only_ways(['normal']),
      extra_files(['LogicalRetainedEnum.sh', 'LogicalRetainedEnum.hs', 'LogicalRetainedEnumProvider.hs'])],
     run_command, ['bash LogicalRetainedEnum.sh "{compiler}" "{libdir}"'])

test('LogicalOpenResults',
     [only_ways(['normal']),
      extra_files(['LogicalOpenResults.sh', 'LogicalOpenResults.hs',
                   'LogicalOpenResultsProvider.hs'])],
     run_command, ['bash LogicalOpenResults.sh "{compiler}" "{libdir}"'])
test('LogicalNewtypeField',
     [only_ways(['normal']),
      extra_files(['LogicalNewtypeField.sh', 'LogicalNewtypeField.hs',
                   'LogicalNewtypeFieldProvider.hs', 'LogicalContainerValidators.hs'])],
     run_command, ['bash LogicalNewtypeField.sh "{compiler}" "{libdir}"'])
test('LogicalBoolObservation',
     [only_ways(['normal']),
      extra_files(['LogicalBoolObservation.sh', 'LogicalBoolObservation.hs',
                   'LogicalBoolObservationProvider.hs', 'LogicalBoolObservationTypes.hs'])],
     run_command, ['bash LogicalBoolObservation.sh "{compiler}" "{libdir}"'])
test('LogicalDynamicSequence',
     [only_ways(['normal']),
      extra_files(['LogicalDynamicSequence.sh', 'LogicalDynamicSequence.hs',
                   'LogicalDynamicSequenceRebuild.hs', 'LogicalDynamicSequenceValidator.hs',
                   'LogicalNewtypeFieldProvider.hs', 'LogicalContainerValidators.hs'])],
     run_command, ['bash LogicalDynamicSequence.sh "{compiler}" "{libdir}"'])
test('LogicalContainers',
     [only_ways(['normal']),
      extra_files(['LogicalContainers.sh', 'LogicalContainers.hs',
                   'LogicalContainerProvider.hs', 'LogicalContainerValidators.hs'])],
     run_command, ['bash LogicalContainers.sh "{compiler}" "{libdir}"'])
test('LogicalEnumerationArguments',
     [only_ways(['normal']),
      extra_files(['LogicalEnumerationArguments.sh', 'LogicalEnumerationArguments.hs',
                   'LogicalEnumerationProvider.hs'])],
     run_command, ['bash LogicalEnumerationArguments.sh "{compiler}" "{libdir}"'])

test('LogicalSpecConstr',
     [only_ways(['normal']),
      extra_files(['LogicalSpecConstr.sh', 'LogicalSpecConstr.hs',
                   'LogicalSpecConstrClient.hs', 'LogicalSpecConstrCurried.hs',
                   'LogicalSpecConstrData.hs'])],
     run_command, ['bash LogicalSpecConstr.sh "{compiler}" "{libdir}"'])
test('LogicalTypeLambdaCase',
     [only_ways(['normal']), extra_files(['LogicalTypeLambdaCase.sh'])],
     run_command, ['bash LogicalTypeLambdaCase.sh "{compiler}" "{libdir}"'])

test('SystemDEMobileEnumeration', [only_ways(['normal'])], compile_and_run,
     ['-O0 -dcore-lint -dstg-lint'])
test('SystemDEMobileEnumerationO2',
     [only_ways(['normal']), extra_files(['SystemDEMobileEnumeration.hs']),
      use_specs({'stdout': 'SystemDEMobileEnumeration.stdout'})],
     multimod_compile_and_run, ['SystemDEMobileEnumeration', '-O2 -dcore-lint -dstg-lint'])

test('SystemDELogicalStructuralCase',
     [only_ways(['normal']),
      extra_files(['SystemDELogicalStructuralCase.sh', 'SystemDELogicalStructuralCase.hs',
                   'SystemDELogicalLetClient.hs', 'SystemDELogicalComputedCase.hs'])],
     run_command, ['bash SystemDELogicalStructuralCase.sh "{compiler}" "{libdir}"'])

test('SystemDEErasedLogical',
     [only_ways(['normal']),
      extra_files(['SystemDEErasedLogical.sh', 'SystemDEErasedLogical.hs',
                   'SystemDEErasedLogicalProvider.hs', 'SystemDEErasedLogicalClient.hs'])],
     run_command, ['bash SystemDEErasedLogical.sh "{compiler}" "{libdir}"'])

test('SystemDELogicalCallbacks',
     [only_ways(['normal']),
      extra_files(['SystemDELogicalCallbacks.sh', 'SystemDELogicalCallbacksProvider.hs',
                   'SystemDELogicalCallbacksClient.hs'])],
     run_command, ['bash SystemDELogicalCallbacks.sh "{compiler}" "{libdir}"'])

test('SystemDECheckedReflectEq',
     [only_ways(['normal']),
      extra_files(['SystemDECheckedReflectEq.sh', 'SystemDECheckedReflectEq.hs',
                   'SystemDECheckedReflectProvider.hs'])],
     run_command, ['bash SystemDECheckedReflectEq.sh "{compiler}" "{libdir}"'])

test('SystemDELogicalTidyResult',
     [only_ways(['normal']), extra_files(['SystemDELogicalTidyResultProvider.hs'])],
     multimod_compile_and_run, ['SystemDELogicalTidyResult', '-O0 -dcore-lint -dstg-lint'])
test('SystemDELogicalTidyResultO2',
     [only_ways(['normal']),
      extra_files(['SystemDELogicalTidyResult.hs', 'SystemDELogicalTidyResultProvider.hs']),
      use_specs({'stdout': 'SystemDELogicalTidyResult.stdout'})],
     multimod_compile_and_run, ['SystemDELogicalTidyResult', '-O2 -dcore-lint -dstg-lint'])

test('SystemDEStrictLogical',
     [only_ways(['normal']),
      extra_files(['SystemDEStrictLogical.sh', 'SystemDEStrictLogicalProvider.hs'])],
     run_command, ['bash SystemDEStrictLogical.sh "{compiler}" "{libdir}"'])

test('SystemDEModifierProvenance',
     [only_ways(['normal']), req_interp, req_rts_linker,
      extra_files(['SystemDEModifierProvenance.sh', 'SystemDEProgrammaticOff.hs',
                   'SystemDEModifierQuotes.hs', 'SystemDEModifierSpliceOff.hs'])],
     run_command, ['bash SystemDEModifierProvenance.sh "{compiler}" ' + config.ghc_th_way_flags])

test('SystemDELogicalEqualityGate',
     [only_ways(['normal']),
      extra_files(['SystemDELogicalEqualityGate.sh', 'SystemDELogicalEqualityGate.hs',
                   'SystemDELogicalEqualityGateProvider.hs'])],
     run_command, ['bash SystemDELogicalEqualityGate.sh "{compiler}" "{libdir}"'])

test('SystemDENamedLogicalResult',
     [only_ways(['normal']),
      extra_files(['SystemDENamedLogicalResult.sh',
                   'SystemDENamedLogicalResultProvider.hs',
                   'SystemDENamedLogicalResultRule.hs',
                   'SystemDENamedLogicalResultClient.hs'])],
     run_command, ['bash SystemDENamedLogicalResult.sh "{compiler}" "{libdir}"'])

test('SystemDELogicalSoundness',
     [only_ways(['normal']),
      extra_files(['SystemDELogicalSoundness.sh'])],
     run_command, ['bash SystemDELogicalSoundness.sh "{compiler}" "{libdir}"'])

test('SystemDELogicalReturnIface',
     [only_ways(['normal']),
      extra_files(['SystemDELogicalReturnIface.sh'])],
     run_command, ['bash SystemDELogicalReturnIface.sh "{compiler}" "{libdir}"'])

test('LogicalModuleHiddenContracts',
     [only_ways(['normal']),
      extra_files(['LogicalModuleHiddenContracts.sh'])],
     run_command, ['bash LogicalModuleHiddenContracts.sh "{compiler}" "{libdir}"'])

test('TotalityScope',
     [only_ways(['normal']),
      extra_files(['TotalityScope.sh'])],
     run_command, ['bash TotalityScope.sh "{compiler}" "{libdir}"'])

test('SystemDETotalLogicalReturn',
     [only_ways(['normal']),
      extra_files(['SystemDETotalLogicalReturn.sh'])],
     run_command, ['bash SystemDETotalLogicalReturn.sh "{compiler}" "{libdir}"'])

test('SystemDEPreErasureVerify',
     [req_plugins, req_rts_linker, only_ways(['normal']),
      extra_files(['SystemDEPreErasureVerify.sh'])],
     run_command, ['bash SystemDEPreErasureVerify.sh "{compiler}" "{libdir}"'])

test('SizedAndLogical',
     [only_ways(['normal']), extra_files(['SizedAndLogicalProvider.hs'])],
     multimod_compile_and_run,
     ['SizedAndLogical', '-O1 -fwrite-totality -dcore-lint -dstg-lint -dcmm-lint -package ghc-experimental'])

test('CastCoercionArgLint',
     [req_host_target_ghc, extra_run_opts(f'"{config.libdir}"'), only_ways(['normal'])],
     compile_and_run, ['-package ghc'])
test('NativeDFunSpecialiseO1',
     [only_ways(['normal']), extra_files(['NativeDFunSpecialise.hs']),
      use_specs({'stdout': 'NativeDFunSpecialise.stdout'})],
     multimod_compile_and_run, ['NativeDFunSpecialise', '-O1 -dcore-lint'])
test('NativeDFunSpecialiseO2',
     [only_ways(['normal']), extra_files(['NativeDFunSpecialise.hs']),
      use_specs({'stdout': 'NativeDFunSpecialise.stdout'})],
     multimod_compile_and_run, ['NativeDFunSpecialise', '-O2 -dcore-lint'])
test('HasochismDependentO1',
     [only_ways(['normal']), extra_files(['HasochismDependent.hs']),
      use_specs({'stdout': 'HasochismDependent.stdout'})],
     multimod_compile_and_run, ['HasochismDependent', '-O1 -dcore-lint'])
test('HasochismDependentO2',
     [only_ways(['normal']), extra_files(['HasochismDependent.hs']),
      use_specs({'stdout': 'HasochismDependent.stdout'})],
     multimod_compile_and_run, ['HasochismDependent', '-O2 -dcore-lint'])
test('RetainedRefineRun',
     [extra_files(['../should_compile/RetainedFieldTableLib.hs', '../should_compile/RetainedCaseRefine.hs'])],
     multimod_compile_and_run, ['RetainedRefineRun', '-dcore-lint -dstg-lint'])
test('RetainedRefineRunO1',
     [only_ways(['normal']),
      extra_files(['../should_compile/RetainedFieldTableLib.hs', '../should_compile/RetainedCaseRefine.hs',
                   'RetainedRefineRun.hs']),
      use_specs({'stdout': 'RetainedRefineRun.stdout'})],
     multimod_compile_and_run, ['RetainedRefineRun', '-O1 -dcore-lint -dstg-lint'])
test('RetainedRefineRunO2',
     [only_ways(['normal']),
      extra_files(['../should_compile/RetainedFieldTableLib.hs', '../should_compile/RetainedCaseRefine.hs',
                   'RetainedRefineRun.hs']),
      use_specs({'stdout': 'RetainedRefineRun.stdout'})],
     multimod_compile_and_run, ['RetainedRefineRun', '-O2 -dcore-lint -dstg-lint'])
test('RetainedConArgRun',
     [extra_files(['../should_compile/RetainedFieldTableLib.hs', '../should_compile/RetainedCaseRefine.hs',
                   '../should_compile/RetainedConArg.hs'])],
     multimod_compile_and_run, ['RetainedConArgRun', '-dcore-lint -dstg-lint'])
test('RetainedConArgRunO1',
     [only_ways(['normal']),
      extra_files(['../should_compile/RetainedFieldTableLib.hs', '../should_compile/RetainedCaseRefine.hs',
                   '../should_compile/RetainedConArg.hs', 'RetainedConArgRun.hs']),
      use_specs({'stdout': 'RetainedConArgRun.stdout'})],
     multimod_compile_and_run, ['RetainedConArgRun', '-O1 -dcore-lint -dstg-lint'])
test('RetainedConArgRunO2',
     [only_ways(['normal']),
      extra_files(['../should_compile/RetainedFieldTableLib.hs', '../should_compile/RetainedCaseRefine.hs',
                   '../should_compile/RetainedConArg.hs', 'RetainedConArgRun.hs']),
      use_specs({'stdout': 'RetainedConArgRun.stdout'})],
     multimod_compile_and_run, ['RetainedConArgRun', '-O2 -dcore-lint -dstg-lint'])
test('LateConResultTyCon',
     [extra_files(['LateConResultTyConProv.hs'])],
     multimod_compile_and_run, ['LateConResultTyCon', '-O0 -dcore-lint -dstg-lint'])
test('LateConResultTyConO2',
     [only_ways(['normal']),
      extra_files(['LateConResultTyConProv.hs', 'LateConResultTyCon.hs']),
      use_specs({'stdout': 'LateConResultTyCon.stdout'})],
     multimod_compile_and_run, ['LateConResultTyCon', '-O2 -dcore-lint -dstg-lint'])
test('NativeExistsPatSynResult',
     [extra_files(['NativeExistsPatSynResultProv.hs'])],
     multimod_compile_and_run, ['NativeExistsPatSynResult', '-O0 -dcore-lint -dstg-lint'])
test('NativeExistsPatSynResultO2',
     [only_ways(['normal']),
      extra_files(['NativeExistsPatSynResultProv.hs', 'NativeExistsPatSynResult.hs']),
      use_specs({'stdout': 'NativeExistsPatSynResult.stdout'})],
     multimod_compile_and_run, ['NativeExistsPatSynResult', '-O2 -dcore-lint -dstg-lint'])
test('ThTypedQuotePlumbing',
     [req_th, req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['ThTypedQuotePlumbingLib.hs'])],
     multimod_compile_and_run, ['ThTypedQuotePlumbing', '-O0 -dcore-lint ' + config.ghc_th_way_flags])
test('RetainedSortedRefineRun',
     [extra_files(['../should_compile/RetainedSortedRefineLib.hs',
                   '../should_compile/RetainedSortedRefine.hs'])],
     multimod_compile_and_run, ['RetainedSortedRefineRun', '-O0 -dcore-lint -dstg-lint'])
test('RetainedSortedRefineRunO2',
     [only_ways(['normal']),
      extra_files(['../should_compile/RetainedSortedRefineLib.hs',
                   '../should_compile/RetainedSortedRefine.hs',
                   'RetainedSortedRefineRun.hs']),
      use_specs({'stdout': 'RetainedSortedRefineRun.stdout'})],
     multimod_compile_and_run, ['RetainedSortedRefineRun', '-O2 -dcore-lint -dstg-lint'])
test('PatSynLateSteps',
     [only_ways(['normal']), extra_files(['PatSynLateStepsLib.hs'])],
     multimod_compile_and_run, ['PatSynLateSteps', '-O0 -dcore-lint -dstg-lint'])
test('PatSynLateStepsO2',
     [only_ways(['normal']), extra_files(['PatSynLateStepsLib.hs', 'PatSynLateSteps.hs']),
      use_specs({'stdout': 'PatSynLateSteps.stdout'})],
     multimod_compile_and_run, ['PatSynLateSteps', '-O2 -dcore-lint -dstg-lint'])
test('DepCaseOpenFamScrut',
     [only_ways(['normal']), extra_files(['DepCaseOpenFamScrut.hs']),
      use_specs({'stdout': 'DepCaseOpenFamScrut.stdout'})],
     multimod_compile_and_run, ['DepCaseOpenFamScrut', '-O0 -dcore-lint -dstg-lint'])
test('DepCaseOpenFamScrutO2',
     [only_ways(['normal']), extra_files(['DepCaseOpenFamScrut.hs']),
      use_specs({'stdout': 'DepCaseOpenFamScrut.stdout'})],
     multimod_compile_and_run, ['DepCaseOpenFamScrut', '-O2 -dcore-lint -dstg-lint'])
test('RetainedConResultIndex',
     [only_ways(['normal']),
      extra_files(['RetainedConResultIndexLib.hs', 'RetainedConResultIndex.hs']),
      use_specs({'stdout': 'RetainedConResultIndex.stdout'})],
     multimod_compile_and_run, ['RetainedConResultIndex', '-O0 -dcore-lint -dstg-lint'])
test('RetainedConResultIndexO2',
     [only_ways(['normal']),
      extra_files(['RetainedConResultIndexLib.hs', 'RetainedConResultIndex.hs']),
      use_specs({'stdout': 'RetainedConResultIndex.stdout'})],
     multimod_compile_and_run, ['RetainedConResultIndex', '-O2 -dcore-lint -dstg-lint'])
test('RetainedSortedConArgRun',
     [extra_files(['../should_compile/RetainedSortedRefineLib.hs',
                   '../should_compile/RetainedSortedRefine.hs',
                   '../should_compile/RetainedSortedConArg.hs'])],
     multimod_compile_and_run, ['RetainedSortedConArgRun', '-O0 -dcore-lint -dstg-lint'])
test('RetainedSortedConArgRunO2',
     [only_ways(['normal']),
      extra_files(['../should_compile/RetainedSortedRefineLib.hs',
                   '../should_compile/RetainedSortedRefine.hs',
                   '../should_compile/RetainedSortedConArg.hs',
                   'RetainedSortedConArgRun.hs']),
      use_specs({'stdout': 'RetainedSortedConArgRun.stdout'})],
     multimod_compile_and_run, ['RetainedSortedConArgRun', '-O2 -dcore-lint -dstg-lint'])
test('NativeSimplifiedCore',
     [extra_files(['NativeSimplifiedCoreProv.hs'])],
     multimod_compile_and_run,
     ['NativeSimplifiedCore', '-O0 -fwrite-if-simplified-core -dcore-lint -dstg-lint'])
test('NativeSimplifiedCoreO2',
     [only_ways(['normal']),
      extra_files(['NativeSimplifiedCoreProv.hs', 'NativeSimplifiedCore.hs']),
      use_specs({'stdout': 'NativeSimplifiedCore.stdout'})],
     multimod_compile_and_run,
     ['NativeSimplifiedCore', '-O2 -fwrite-if-simplified-core -dcore-lint -dstg-lint'])
test('NativeSimplifiedCoreHydrate',
     [req_th, req_interp, unless(ghc_dynamic(), skip), only_ways(['normal']),
      extra_files(['NativeSimplifiedCoreProv.hs', 'NativeSimplifiedCoreTH.hs'])],
     makefile_test, ['NativeSimplifiedCoreHydrate'])
test('NativeDependentProf',
     [extra_files(['NativeDependentProfCore.hs', 'NativeDependentProfScoped.hs'])],
     multimod_compile_and_run,
     ['NativeDependentProf', '-O0 -fprof-auto -fprof-callers=*.* -fprof-late -fprof-late-overloaded-calls -g2 -dcore-lint -dstg-lint'])
test('NativeDependentProfO2',
     [only_ways(['normal']),
      extra_files(['NativeDependentProfCore.hs', 'NativeDependentProfScoped.hs', 'NativeDependentProf.hs']),
      use_specs({'stdout': 'NativeDependentProf.stdout'})],
     multimod_compile_and_run,
     ['NativeDependentProf', '-O2 -fprof-auto -fprof-callers=*.* -fprof-late -fprof-late-overloaded-calls -g2 -dcore-lint -dstg-lint'])
test('NativeWayProfLint',
     [req_host_target_ghc, extra_run_opts(f'"{config.libdir}"'), only_ways(['normal']),
      extra_files(['NativeDependentProfCore.hs', 'NativeDependentProfScoped.hs'])],
     compile_and_run, ['-package ghc'])
test('NativeOpaqueCallHpc',
     [omit_ways(ghci_ways)],
     compile_and_run, ['-O0 -fhpc -package hpc -dcore-lint -dstg-lint'])
test('NativeOpaqueCallHpcO2',
     [only_ways(['normal']),
      extra_files(['NativeOpaqueCallHpc.hs']),
      use_specs({'stdout': 'NativeOpaqueCallHpc.stdout'})],
     multimod_compile_and_run, ['NativeOpaqueCallHpc', '-O2 -fhpc -package hpc -dcore-lint -dstg-lint'])
test('ThReifyRetainedApps',
     [req_th,
      extra_files(['ThReifyRetainedAppsLib.hs'])],
     multimod_compile_and_run, ['ThReifyRetainedApps', '-O0 -dcore-lint -dstg-lint'])
test('ThReifyRetainedAppsO2',
     [req_th, only_ways(['normal']),
      extra_files(['ThReifyRetainedAppsLib.hs', 'ThReifyRetainedApps.hs']),
      use_specs({'stdout': 'ThReifyRetainedApps.stdout'})],
     multimod_compile_and_run, ['ThReifyRetainedApps', '-O2 -dcore-lint -dstg-lint'])
test('ThRetainedConQuote',
     [req_th,
      extra_files(['ThRetainedConQuoteLib.hs'])],
     multimod_compile_and_run, ['ThRetainedConQuote', '-O0 -dcore-lint -dstg-lint'])
test('ThRetainedConQuoteO2',
     [req_th, only_ways(['normal']),
      extra_files(['ThRetainedConQuoteLib.hs', 'ThRetainedConQuote.hs']),
      use_specs({'stdout': 'ThRetainedConQuote.stdout'})],
     multimod_compile_and_run, ['ThRetainedConQuote', '-O2 -dcore-lint -dstg-lint'])
test('ThClassMethodHeaders',
     [req_th,
      extra_files(['ThClassMethodHeadersLib.hs'])],
     multimod_compile_and_run, ['ThClassMethodHeaders', '-O0 -dcore-lint -dstg-lint'])
test('ThClassMethodHeadersO2',
     [req_th, only_ways(['normal']),
      extra_files(['ThClassMethodHeadersLib.hs', 'ThClassMethodHeaders.hs']),
      use_specs({'stdout': 'ThClassMethodHeaders.stdout'})],
     multimod_compile_and_run, ['ThClassMethodHeaders', '-O2 -dcore-lint -dstg-lint'])
test('ThModifiers',
     [req_th,
      extra_files(['ThModifiersLib.hs'])],
     multimod_compile_and_run, ['ThModifiers', '-O0 -dcore-lint -dstg-lint'])
test('ThModifiersO2',
     [req_th, only_ways(['normal']),
      extra_files(['ThModifiersLib.hs', 'ThModifiers.hs']),
      use_specs({'stdout': 'ThModifiers.stdout'})],
     multimod_compile_and_run, ['ThModifiers', '-O2 -dcore-lint -dstg-lint'])
test('Ghc2024DependentBaseline',
     [req_interp],
     compile_and_run, ['-O0 -dcore-lint -dstg-lint'])
test('Ghc2021DependentBaseline',
     [req_interp],
     compile_and_run, ['-O0 -dcore-lint -dstg-lint'])
test('DependentDeepSubsumptionRun',
     normal,
     compile_and_run, ['-O0 -dcore-lint -dstg-lint'])
test('DependentDeepSubsumptionRunO1',
     [only_ways(['normal']),
      extra_files(['DependentDeepSubsumptionRun.hs']),
      use_specs({'stdout': 'DependentDeepSubsumptionRun.stdout'})],
     multimod_compile_and_run, ['DependentDeepSubsumptionRun', '-O1 -dcore-lint -dstg-lint'])
test('DependentImpredicativeRun',
     normal,
     compile_and_run, ['-O0 -dcore-lint -dstg-lint'])
test('DependentStrictDataPromoteRun',
     normal,
     compile_and_run, ['-O1 -dcore-lint -dstg-lint'])
test('DependentRecordExtensionsRun',
     normal,
     compile_and_run, ['-O1 -dcore-lint -dstg-lint'])
test('DependentThReifyRetainedRecord',
     [req_th],
     compile_and_run, ['-O0 -dcore-lint -dstg-lint'])
test('DependentThReifyRetainedRecordO2',
     [req_th, only_ways(['normal']),
      extra_files(['DependentThReifyRetainedRecord.hs']),
      use_specs({'stdout': 'DependentThReifyRetainedRecord.stdout'})],
     multimod_compile_and_run, ['DependentThReifyRetainedRecord', '-O2 -dcore-lint -dstg-lint'])
test('DependentImpredicativeHigherRankRun',
     normal,
     compile_and_run, ['-O0 -dcore-lint -dstg-lint'])
test('DependentImpredicativeHigherRankRunO1',
     [only_ways(['normal']),
      extra_files(['DependentImpredicativeHigherRankRun.hs']),
      use_specs({'stdout': 'DependentImpredicativeHigherRankRun.stdout'})],
     multimod_compile_and_run, ['DependentImpredicativeHigherRankRun', '-O1 -dcore-lint -dstg-lint'])
test('NativeExistentialCallCase',
     [only_ways(['normal']),
      extra_files(['NativeExistentialCallCase.sh', 'NativeExistentialCallCase.hs',
                   'NativeExistentialCallCaseProv.hs', 'NativeExistentialCallCaseReject.hs'])],
     run_command, ['bash NativeExistentialCallCase.sh "{compiler}" "{libdir}"'])
test('NativeInlinedResultCase',
     [only_ways(['normal']),
      extra_files(['NativeInlinedResultCase.sh', 'NativeInlinedResultCase.hs',
                   'NativeInlinedResultCaseProv.hs', 'NativeInlinedResultCaseReject.hs'])],
     run_command, ['bash NativeInlinedResultCase.sh "{compiler}" "{libdir}"'])
test('NativeLetIndexedCaseRun',
     normal,
     compile_and_run, ['-O0 -dcore-lint -dstg-lint'])
test('NativeLetIndexedCaseRunO1',
     [only_ways(['normal']),
      extra_files(['NativeLetIndexedCaseRun.hs']),
      use_specs({'stdout': 'NativeLetIndexedCaseRun.stdout'})],
     multimod_compile_and_run, ['NativeLetIndexedCaseRun', '-O1 -dcore-lint -dstg-lint'])
test('NativeForEachExprSigRun',
     normal,
     compile_and_run, ['-O0 -dcore-lint -dstg-lint'])
test('NativeForEachExprSigRunO1',
     [only_ways(['normal']),
      extra_files(['NativeForEachExprSigRun.hs']),
      use_specs({'stdout': 'NativeForEachExprSigRun.stdout'})],
     multimod_compile_and_run, ['NativeForEachExprSigRun', '-O1 -dcore-lint -dstg-lint'])
test('NativeHigherRankConFieldRun',
     normal,
     compile_and_run, ['-O0 -dcore-lint -dstg-lint'])
test('NativeHigherRankConFieldRunO1',
     [only_ways(['normal']),
      extra_files(['NativeHigherRankConFieldRun.hs']),
      use_specs({'stdout': 'NativeHigherRankConFieldRun.stdout'})],
     multimod_compile_and_run, ['NativeHigherRankConFieldRun', '-O1 -dcore-lint -dstg-lint'])
test('NativeTypeCaseExtraSitesRun',
     normal,
     compile_and_run, ['-O0 -dcore-lint -dstg-lint'])
test('NativeTypeCaseExtraSitesRunO1',
     [only_ways(['normal']),
      extra_files(['NativeTypeCaseExtraSitesRun.hs']),
      use_specs({'stdout': 'NativeTypeCaseExtraSitesRun.stdout'})],
     multimod_compile_and_run, ['NativeTypeCaseExtraSitesRun', '-O1 -dcore-lint -dstg-lint'])
test('NativeOptFlagsRun',
     [only_ways(['normal'])],
     compile_and_run, ['-O2 -flate-specialise -fworker-wrapper-cbv -fspec-eval-dictfun -dcore-lint -dstg-lint'])
test('NativeSeqResultIndex',
     [only_ways(['normal']), extra_files(['NativeSeqResultIndexData.hs'])],
     multimod_compile_and_run,
     ['NativeSeqResultIndex', '-O0 -fno-omit-interface-pragmas -dcore-lint -dstg-lint'])
test('NativeSeqResultIndexO2',
     [only_ways(['normal']),
      extra_files(['NativeSeqResultIndex.hs', 'NativeSeqResultIndexData.hs']),
      use_specs({'stdout': 'NativeSeqResultIndex.stdout'})],
     multimod_compile_and_run, ['NativeSeqResultIndex', '-O2 -dcore-lint -dstg-lint'])
test('NativeOpaqueWitnessPattern',
     [only_ways(['normal']), extra_files(['NativeOpaqueWitnessPatternData.hs'])],
     multimod_compile_and_run,
     ['NativeOpaqueWitnessPattern', '-O0 -Werror=incomplete-patterns -dcore-lint -dstg-lint'])
test('NativeOpaqueWitnessPatternO2',
     [only_ways(['normal']),
      extra_files(['NativeOpaqueWitnessPattern.hs', 'NativeOpaqueWitnessPatternData.hs']),
      use_specs({'stdout': 'NativeOpaqueWitnessPattern.stdout'})],
     multimod_compile_and_run,
     ['NativeOpaqueWitnessPattern', '-O2 -Werror=incomplete-patterns -dcore-lint -dstg-lint'])
test('NativeNonTypeParamRecordRun',
     normal,
     compile_and_run, ['-O0 -dcore-lint -dstg-lint'])
test('NativeNonTypeParamRecordRunO1',
     [only_ways(['normal']),
      extra_files(['NativeNonTypeParamRecordRun.hs']),
      use_specs({'stdout': 'NativeNonTypeParamRecordRun.stdout'})],
     multimod_compile_and_run, ['NativeNonTypeParamRecordRun', '-O1 -dcore-lint -dstg-lint'])
test('NativeForEachSpecialiseRun',
     [only_ways(['normal'])],
     compile_and_run, ['-O1 -dcore-lint -dstg-lint'])
test('NativeForEachSpecialiseRunO2',
     [only_ways(['normal']),
      extra_files(['NativeForEachSpecialiseRun.hs']),
      use_specs({'stdout': 'NativeForEachSpecialiseRun.stdout'})],
     multimod_compile_and_run, ['NativeForEachSpecialiseRun', '-O2 -dcore-lint -dstg-lint'])
test('NativeNestedRetainedTypeCaseRun',
     normal,
     compile_and_run, ['-O0 -dcore-lint -dstg-lint'])
test('NativeNestedRetainedTypeCaseRunO1',
     [only_ways(['normal']),
      extra_files(['NativeNestedRetainedTypeCaseRun.hs']),
      use_specs({'stdout': 'NativeNestedRetainedTypeCaseRun.stdout'})],
     multimod_compile_and_run, ['NativeNestedRetainedTypeCaseRun', '-O1 -dcore-lint -dstg-lint'])
test('LogicalModuleContracts',
     [only_ways(['normal']),
      extra_files(['LogicalModuleContracts.sh'])],
     run_command, ['bash LogicalModuleContracts.sh "{compiler}" "{libdir}"'])

test('NativeCseLambdaBinderMode', [only_ways(['normal'])], compile_and_run,
     ['-O2 -dcore-lint'])

test('NativePmcRetainedRefinement', normal, compile_and_run,
     ['-Werror=overlapping-patterns -Werror=incomplete-patterns'])

test('LogicalJoinErasedDemand', [only_ways(['normal'])], compile_and_run,
     ['-O2 -dcore-lint -dstg-lint'])

test('LogicalEqualityPremises',
     [only_ways(['normal']),
      extra_files(['LogicalEqualityPremises.sh', 'LogicalEqualityPremisesBasis.hs',
                   'LogicalEqualityPremisesProvider.hs', 'LogicalEqualityPremisesClient.hs'])],
     run_command, ['bash LogicalEqualityPremises.sh "{compiler}" "{libdir}"'])

test('MaybeResultContinuation',
     [only_ways(['normal']),
      extra_files(['MaybeResultContinuation.sh', 'MaybeResultContinuationProvider.hs',
                   'MaybeResultContinuationClient.hs', 'MaybeResultContinuationWithheld.hs'])],
     run_command, ['bash MaybeResultContinuation.sh "{compiler}" "{libdir}"'])

test('LogicalErasedLemma',
     [only_ways(['normal']), extra_files(['LogicalErasedLemma.sh'])],
     run_command, ['bash LogicalErasedLemma.sh "{compiler}" "{libdir}"'])
test('LogicalFamilyEvidence',
     [only_ways(['normal']), extra_files(['LogicalFamilyEvidence.sh'])],
     run_command, ['bash LogicalFamilyEvidence.sh "{compiler}" "{libdir}"'])
test('LogicalProjectionFail',
     [only_ways(['normal']), extra_files(['LogicalProjectionFail.sh'])],
     run_command, ['bash LogicalProjectionFail.sh "{compiler}" "{libdir}"'])
test('LogicalGivenEquality',
     [only_ways(['normal']),
      extra_files(['LogicalGivenEquality.sh', 'LogicalGivenEquality.hs',
                   'LogicalGivenEqualityMatches.hs',
                   'LogicalGivenEqualityProvider.hs'])],
     run_command, ['bash LogicalGivenEquality.sh "{compiler}" "{libdir}"'])
test('LogicalEqualityResults',
     [only_ways(['normal']), extra_files(['LogicalEqualityResults.sh'])],
     run_command, ['bash LogicalEqualityResults.sh "{compiler}" "{libdir}"'])
test('GAcoDTsRun',
     [extra_files(['GAcoDTsProvider.hs'])],
     multimod_compile_and_run, ['GAcoDTsRun', '-dcore-lint -dstg-lint'])
test('GAcoDTsStrict', normal, compile_and_run, ['-dcore-lint -dstg-lint'])

test('LogicalReexportedPackage',
     [only_ways(['normal']), extra_files(['LogicalReexportedPackage.sh'])],
     run_command, ['bash LogicalReexportedPackage.sh "{compiler}" "{libdir}"'])
test('LogicalRetainedDefault',
     [only_ways(['normal']), extra_files(['LogicalRetainedDefault.sh'])],
     run_command, ['bash LogicalRetainedDefault.sh "{compiler}" "{libdir}"'])

test('LogicalStructuralSynonyms',
     [only_ways(['normal']), extra_files(['LogicalStructuralSynonyms.sh'])],
     run_command, ['bash LogicalStructuralSynonyms.sh "{compiler}" "{libdir}"'])

test('LogicalNamedProof',
     [only_ways(['normal']), extra_files(['LogicalNamedProof.sh'])],
     run_command, ['bash LogicalNamedProof.sh "{compiler}" "{libdir}"'])

test('LogicalIndexedPremise',
     [only_ways(['normal']),
      extra_files(['LogicalIndexedPremise.sh', 'LogicalIndexedPremise.hs',
                   'LogicalIndexedPremiseProvider.hs'])],
     run_command, ['bash LogicalIndexedPremise.sh "{compiler}" "{libdir}"'])

test('LogicalIndexedPlainHaskell',
     [only_ways(['normal']), extra_files(['LogicalIndexedPlainHaskell.sh'])],
     run_command, ['bash LogicalIndexedPlainHaskell.sh "{compiler}" "{libdir}"'])

test('LogicalIndexedReexport',
     [only_ways(['normal']), extra_files(['LogicalIndexedReexport.sh'])],
     run_command, ['bash LogicalIndexedReexport.sh "{compiler}" "{libdir}"'])
test('LogicalIndexedLoops', [only_ways(['normal'])], compile_and_run, ['-O2 -dcore-lint -dstg-lint'])

test('LogicalIndexedDecision',
     [only_ways(['normal']),
      extra_files(['LogicalIndexedDecision.sh', 'LogicalIndexedDecisionData.hs',
                   'LogicalIndexedDecisionProvider.hs', 'LogicalIndexedDecisionClient.hs'])],
     run_command, ['bash LogicalIndexedDecision.sh "{compiler}" "{libdir}"'])
test('NativeImportedTableReload',
     [req_process, req_host_target_ghc, req_interp, req_rts_linker, only_ways(['normal']),
      extra_run_opts(f'"{config.libdir}"')],
     compile_and_run, ['-package ghc'])

test('NativeLetAliasCoverage', normal, compile_and_run,
     ['-Werror=incomplete-patterns -dcore-lint -dstg-lint'])

test('NativeNestedRetainedFieldGadt', normal, compile_and_run,
     ['-O0 -dcore-lint -dstg-lint'])
test('NativeNestedRetainedFieldGadtO2',
     [only_ways(['normal']),
      extra_files(['NativeNestedRetainedFieldGadt.hs']),
      use_specs({'stdout': 'NativeNestedRetainedFieldGadt.stdout'})],
     multimod_compile_and_run, ['NativeNestedRetainedFieldGadt', '-O2 -dcore-lint -dstg-lint'])

test('NativeDepFunFnDomainEq', normal, compile_and_run,
     ['-O0 -dcore-lint -dstg-lint'])
test('NativeDepFunFnDomainEqO2',
     [only_ways(['normal']),
      extra_files(['NativeDepFunFnDomainEq.hs']),
      use_specs({'stdout': 'NativeDepFunFnDomainEq.stdout'})],
     multimod_compile_and_run, ['NativeDepFunFnDomainEq', '-O2 -dcore-lint -dstg-lint'])

test('NativeNestedRetainedLinear', normal, compile_and_run,
     ['-O0 -dlinear-core-lint -dcore-lint -dstg-lint'])
test('NativeNestedRetainedLinearO2',
     [only_ways(['normal']),
      extra_files(['NativeNestedRetainedLinear.hs']),
      use_specs({'stdout': 'NativeNestedRetainedLinear.stdout'})],
     multimod_compile_and_run, ['NativeNestedRetainedLinear', '-O2 -dcore-lint -dstg-lint'])

test('NativeClosedUninterpGiven',
     [req_interp, req_rts_linker,
      extra_files(['NativeClosedUninterpGivenProv.hs'])],
     multimod_compile_and_run,
     ['NativeClosedUninterpGiven', '-O0 -dcore-lint -dstg-lint ' + config.ghc_th_way_flags])
test('NativeClosedUninterpGivenO2',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['NativeClosedUninterpGivenProv.hs', 'NativeClosedUninterpGiven.hs']),
      use_specs({'stdout': 'NativeClosedUninterpGiven.stdout'})],
     multimod_compile_and_run,
     ['NativeClosedUninterpGiven', '-O2 -dcore-lint -dstg-lint ' + config.ghc_th_way_flags])
test('NativeNewtypeRetainedRun',
     [extra_files(['NativeNewtypeRetainedRunProv.hs'])],
     multimod_compile_and_run, ['NativeNewtypeRetainedRun', '-v0 -dcore-lint -dstg-lint'])
test('NativeNewtypeNestedRetained', normal, compile_and_run,
     ['-dcore-lint -dstg-lint'])
test('NativeNewtypeRefineRun',
     [extra_files(['NativeNewtypeRefineRunProv.hs'])],
     multimod_compile_and_run, ['NativeNewtypeRefineRun', '-v0 -dcore-lint -dstg-lint'])
test('NativeNewtypeRefineRunO2',
     [only_ways(['normal']),
      extra_files(['NativeNewtypeRefineRunProv.hs', 'NativeNewtypeRefineRun.hs'])],
     multimod_compile_and_run, ['NativeNewtypeRefineRun', '-v0 -O2 -dcore-lint -dstg-lint'])
test('NativeNewtypeStrictRefineRun', normal, compile_and_run,
     ['-dcore-lint -dstg-lint'])
test('NativeNewtypeRCInteractions', normal, compile_and_run,
     ['-O0 -dlinear-core-lint -dcore-lint -dstg-lint'])
test('NativeNewtypeRCInteractionsO2',
     [only_ways(['normal']),
      extra_files(['NativeNewtypeRCInteractions.hs']),
      use_specs({'stdout': 'NativeNewtypeRCInteractions.stdout'})],
     multimod_compile_and_run, ['NativeNewtypeRCInteractions', '-O2 -dcore-lint -dstg-lint'])
test('NativeNewtypeEdgeCasesRun', normal, compile_and_run,
     ['-O0 -dcore-lint -dstg-lint'])
test('NativeNewtypeEdgeCasesRunO2',
     [only_ways(['normal']),
      extra_files(['NativeNewtypeEdgeCasesRun.hs']),
      use_specs({'stdout': 'NativeNewtypeEdgeCasesRun.stdout'})],
     multimod_compile_and_run, ['NativeNewtypeEdgeCasesRun', '-O2 -dcore-lint -dstg-lint'])
test('CharKindRepTypeable', normal, compile_and_run,
     ['-O0 -dcore-lint -dstg-lint'])
test('CharKindRepTypeableO2',
     [only_ways(['normal']),
      extra_files(['CharKindRepTypeable.hs']),
      use_specs({'stdout': 'CharKindRepTypeable.stdout'})],
     multimod_compile_and_run, ['CharKindRepTypeable', '-O2 -dcore-lint -dstg-lint'])
test('NativeMillerExistentialGadt', normal, compile_and_run,
     ['-O0 -dcore-lint -dstg-lint'])
test('NativeMillerExistentialGadtO2',
     [only_ways(['normal']),
      extra_files(['NativeMillerExistentialGadt.hs']),
      use_specs({'stdout': 'NativeMillerExistentialGadt.stdout'})],
     multimod_compile_and_run, ['NativeMillerExistentialGadt', '-O2 -dcore-lint -dstg-lint'])
test('NativeRetainedCaseParenCon', normal, compile_and_run,
     ['-O0 -dcore-lint -dstg-lint'])
test('NativeRetainedCaseParenConO2',
     [only_ways(['normal']),
      extra_files(['NativeRetainedCaseParenCon.hs']),
      use_specs({'stdout': 'NativeRetainedCaseParenCon.stdout'})],
     multimod_compile_and_run, ['NativeRetainedCaseParenCon', '-O2 -dcore-lint -dstg-lint'])
test('DependentRecordMultiWitnessRun',
     [extra_files(['DependentRecordMultiWitnessProv.hs'])],
     multimod_compile_and_run,
     ['DependentRecordMultiWitnessRun', '-v0 -O0 -dcore-lint -dstg-lint'])
test('DependentRecordMultiWitnessRunO2',
     [only_ways(['normal']),
      extra_files(['DependentRecordMultiWitnessProv.hs', 'DependentRecordMultiWitnessRun.hs']),
      use_specs({'stdout': 'DependentRecordMultiWitnessRun.stdout'})],
     multimod_compile_and_run,
     ['DependentRecordMultiWitnessRun', '-v0 -O2 -dcore-lint -dstg-lint'])
test('DependentRecordMultiWitnessExtRun',
     [req_th, req_interp, req_rts_linker, only_ways(['normal'])],
     compile_and_run, ['-O0 -dcore-lint -dstg-lint ' + config.ghc_th_way_flags])
test('DependentRecordMultiWitnessExtRunO2',
     [req_th, req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['DependentRecordMultiWitnessExtRun.hs']),
      use_specs({'stdout': 'DependentRecordMultiWitnessExtRun.stdout'})],
     multimod_compile_and_run,
     ['DependentRecordMultiWitnessExtRun', '-v0 -O2 -dcore-lint -dstg-lint ' + config.ghc_th_way_flags])
test('NativeForEachQuantConstraintRun',
     [extra_files(['NativeForEachQuantConstraintLib.hs'])],
     multimod_compile_and_run,
     ['NativeForEachQuantConstraintRun', '-v0 -O0 -dcore-lint -dstg-lint'])
test('NativeForEachQuantConstraintRunO2',
     [only_ways(['normal']),
      extra_files(['NativeForEachQuantConstraintLib.hs', 'NativeForEachQuantConstraintRun.hs']),
      use_specs({'stdout': 'NativeForEachQuantConstraintRun.stdout'})],
     multimod_compile_and_run,
     ['NativeForEachQuantConstraintRun', '-v0 -O2 -dcore-lint -dstg-lint'])
test('NativePatSynSourceRun',
     [extra_files(['NativePatSynSourceLib.hs'])],
     multimod_compile_and_run,
     ['NativePatSynSourceRun', '-v0 -O0 -dcore-lint -dstg-lint'])
test('NativePatSynSourceRunO2',
     [only_ways(['normal']),
      extra_files(['NativePatSynSourceLib.hs', 'NativePatSynSourceRun.hs']),
      use_specs({'stdout': 'NativePatSynSourceRun.stdout'})],
     multimod_compile_and_run,
     ['NativePatSynSourceRun', '-v0 -O2 -dcore-lint -dstg-lint'])
test('NativePatSynDupBinderRun',
     normal,
     compile_and_run,
     ['-O0 -dcore-lint -dstg-lint'])
test('NativePatSynDupBinderRunO2',
     [only_ways(['normal']),
      extra_files(['NativePatSynDupBinderRun.hs']),
      use_specs({'stdout': 'NativePatSynDupBinderRun.stdout'})],
     multimod_compile_and_run,
     ['NativePatSynDupBinderRun', '-v0 -O2 -dcore-lint -dstg-lint'])
test('NativeNestedGadtIndexCaseRun',
     normal,
     compile_and_run,
     ['-O0 -dcore-lint -dstg-lint'])
test('NativeNestedGadtIndexCaseRunO2',
     [only_ways(['normal']),
      extra_files(['NativeNestedGadtIndexCaseRun.hs']),
      use_specs({'stdout': 'NativeNestedGadtIndexCaseRun.stdout'})],
     multimod_compile_and_run,
     ['NativeNestedGadtIndexCaseRun', '-v0 -O2 -dcore-lint -dstg-lint'])
test('HoleFitPluginCandOrder',
     [req_host_target_ghc, extra_run_opts(f'"{config.libdir}"'), only_ways(['normal']),
      extra_files(['HoleFitPluginCandOrderProv.hs',
                   'HoleFitPluginCandOrderDep.hs',
                   'HoleFitPluginCandOrderDepRigid.hs',
                   'HoleFitPluginCandOrderRigid.hs'])],
     compile_and_run, ['-package ghc'])
test('NativeLiberateCaseIndexRun',
     [only_ways(['normal'])],
     compile_and_run, ['-O2 -dcore-lint -dstg-lint'])
test('ZonkCoVarOccNoTcTyVar',
     [req_host_target_ghc, extra_run_opts(f'"{config.libdir}"'), only_ways(['normal']),
      extra_files(['ZonkCoVarOccNoTcTyVarTarget.hs'])],
     compile_and_run, ['-package ghc'])
test('NativeDepCoreOptRun',
     normal,
     compile_and_run,
     ['-O0 -dcore-lint -dstg-lint'])
test('NativeDepCoreOptRunO2',
     [only_ways(['normal']),
      extra_files(['NativeDepCoreOptRun.hs']),
      use_specs({'stdout': 'NativeDepCoreOptRun.stdout'})],
     multimod_compile_and_run,
     ['NativeDepCoreOptRun', '-v0 -O2 -fno-erase-total-proofs -fno-zap-coercions -dcore-lint -dstg-lint'])
test('NativeWorkWrapStrictFieldRun',
     [only_ways(['normal'])],
     compile_and_run,
     ['-O2 -fno-erase-total-proofs -fno-zap-coercions -dcore-lint -dstg-lint -dcmm-lint'])
# The operand of a retained application is a constant of the module.
for level in ['O1', 'O2']:
    test('RetainedConstantOperand' + level,
         [only_ways(['normal']),
          extra_files(['RetainedConstantOperand.hs', 'RetainedConstantOperandLib.hs']),
          use_specs({'stdout': 'RetainedConstantOperand.stdout'})],
         multimod_compile_and_run,
         ['RetainedConstantOperand', '-v0 -' + level + ' -dcore-lint -dstg-lint'])

# The final code of a loop with a proof must be the code of the same loop without the proof.
for program in ['Closed', 'Given', 'Carry', 'Down', 'Lemma']:
    test('LogicalFinalCode' + program,
         [only_ways(['normal']), extra_files(['LogicalFinalCode.sh'])],
         run_command, ['bash LogicalFinalCode.sh "{compiler}" "{libdir}" ' + program])
test('LogicalEvidenceOnce',
     [only_ways(['normal']), extra_files(['LogicalEvidenceOnce.sh'])],
     run_command, ['bash LogicalEvidenceOnce.sh "{compiler}" "{libdir}"'])
test('LogicalCheckedCertificates',
     [only_ways(['normal']), extra_files(['LogicalCheckedCertificates.sh'])],
     run_command, ['bash LogicalCheckedCertificates.sh "{compiler}" "{libdir}"'])
test('LogicalRequires',
     [only_ways(['normal']), extra_files(['LogicalRequires.sh'])],
     run_command, ['bash LogicalRequires.sh "{compiler}" "{libdir}"'])
test('LogicalMatchedOperand',
     [only_ways(['normal']), extra_files(['LogicalMatchedOperand.sh'])],
     run_command, ['bash LogicalMatchedOperand.sh "{compiler}" "{libdir}"'])
test('LogicalModes',
     [only_ways(['normal']), extra_files(['LogicalModes.sh'])],
     run_command, ['bash LogicalModes.sh "{compiler}" "{libdir}"'])
test('LogicalReadsInTurn',
     [only_ways(['normal']), extra_files(['LogicalReadsInTurn.sh'])],
     run_command, ['bash LogicalReadsInTurn.sh "{compiler}" "{libdir}"'])
test('LogicalBootFile',
     [only_ways(['normal']), extra_files(['LogicalBootFile.sh'])],
     run_command, ['bash LogicalBootFile.sh "{compiler}" "{libdir}"'])
test('LogicalStagedCalls',
     [req_th, req_interp, req_rts_linker, only_ways(['normal']), extra_files(['LogicalStagedCalls.sh'])],
     run_command, ['bash LogicalStagedCalls.sh "{compiler}" "{libdir}" ' + config.ghc_th_way_flags])
test('LogicalPluginChanges',
     [req_plugins, req_rts_linker, only_ways(['normal']), extra_files(['LogicalPluginChanges.sh'])],
     run_command, ['bash LogicalPluginChanges.sh "{compiler}" "{libdir}"'])

test('DepFail1', normal, compile_fail, [''])
test('RAE_T32a', req_th, compile_fail, [''])
test('TypeSkolEscape', normal, compile_fail, ['-fprint-explicit-runtime-reps'])
test('BadTelescope', normal, compile_fail, [''])
test('BadTelescope2', normal, compile_fail, [''])
test('BadTelescope3', normal, compile_fail, [''])
test('BadTelescope4', normal, compile_fail, [''])
test('BadTelescope5', normal, compile_fail, [''])
test('PromotedClass', normal, compile_fail, [''])
test('SelfDep', normal, compile_fail, [''])
test('SelfDepCls', normal, compile_fail, [''])
test('RenamingStar', normal, compile_fail, [''])
test('T11407', normal, compile_fail, [''])
test('T11334b', normal, compile_fail, [''])
test('T11471', normal, compile_fail, [''])
test('T12081', normal, compile_fail, [''])
test('T13135', normal, compile_fail, [''])
test('T13601', normal, compile_fail, [''])
test('T13780a', normal, compile_fail, [''])
test('T13780c', [extra_files(['T13780b.hs'])],
                multimod_compile_fail, ['T13780c', ''])
test('T13895', normal, compile_fail, [''])
test('T14066', normal, compile_fail, [''])
test('T14066c', normal, compile_fail, [''])
test('T14066d', normal, compile_fail, [''])
test('T14066e', normal, compile_fail, [''])
test('T14066f', normal, compile_fail, [''])
test('T14066g', normal, compile_fail, [''])
test('T14845_fail1', normal, compile_fail, [''])
test('T14845_fail2', normal, compile_fail, [''])
test('T14845_compile', normal, compile_fail, [''])
test('T15245', normal, compile_fail, [''])
test('T15215', normal, compile_fail, [''])
test('T15308', normal, compile_fail, ['-fno-print-explicit-kinds'])
test('T15343', normal, compile_fail, [''])
test('T15380', normal, compile_fail, [''])
test('T15588', normal, compile_fail, [''])
test('T15591b', normal, compile_fail, [''])
test('T15591c', normal, compile_fail, [''])
test('T15743c', normal, compile_fail, [''])
test('T15743d', normal, compile_fail, [''])
test('T15825', normal, compile_fail, [''])
test('T15859', normal, compile_fail, [''])
test('T15859a', normal, compile_fail, [''])
test('T15264', normal, compile_fail, [''])
test('T16326_Fail1', normal, compile_fail, [''])
test('T16326_Fail2', normal, compile_fail, [''])
test('T16326_Fail3', normal, compile_fail, [''])
test('T16326_Fail4', normal, compile_fail, [''])
test('T16326_Fail5', normal, compile_fail, [''])
test('T16326_Fail6', normal, compile_fail, [''])
test('T16326_Fail7', normal, compile_fail, [''])
test('T16326_Fail8', normal, compile_fail, [''])
test('T16326_Fail9', normal, compile_fail, [''])
test('T16326_Fail10', normal, compile_fail, [''])
test('T16326_Fail11', normal, compile_fail, [''])
test('T16326_Fail12', normal, compile_fail, [''])

test('T16391b', normal, compile_fail, ['-fprint-explicit-runtime-reps'])

# T16391b got an ASSERT error during -ddump-tc-trace (#19495)
# So we run it again with -ddump-tc-trace and a new name
# Little changes in the trace output don't matter; just search for "panic!"
test('T19495', [ grep_errmsg(r'panic!') ], compile_fail, ['-dsuppress-uniques -ddump-tc-trace'])

test('T16344', normal, compile_fail, [''])
test('T16344a', normal, compile_fail, [''])
test('T16418', normal, compile_fail, [''])
test('T17541', normal, compile_fail, [''])
test('T17541b', normal, compile_fail, [''])
test('T13135_simple', normal, compile_fail, [''])
test('T17131', normal, compile_fail, [''])
test('T14880', normal, compile_fail, [''])
test('T14880-2', normal, compile_fail, [''])
test('T15076', normal, compile_fail, [''])
test('T15076b', normal, compile_fail, [''])
test('T17687', normal, compile_fail, [''])
test('T18271', normal, compile_fail, [''])
test('NativeSourceTableWrong',
     extra_files(['../should_compile/ClosedTableLibrary.hs']),
     multimod_compile_fail,
     ['NativeSourceTableWrong', '-v0 -fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeIndexedListContents',
     extra_files(['IndexedPrefix.hs']),
     multimod_compile_fail, ['NativeIndexedListContents', '-v0'])
test('NativeListBoundaryPartial',
     extra_files(['../should_compile/PackedVecLibrary.hs']),
     multimod_compile_fail,
     ['NativeListBoundaryPartial', '-v0 -fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeListIndexDiagnostics',
     extra_files(['../should_compile/PackedVecLibrary.hs',
                  'ParameterizedIndexLibrary.hs']),
     multimod_compile_fail,
     ['NativeListIndexDiagnostics', '-v0 -fwrite-source-equations'])
test('NativeSourcePlusRecursion', normal, compile, [''])
test('NativeSourceProductRule',
     extra_files(['../should_compile/PackedVecLibrary.hs']),
     multimod_compile_fail,
     ['NativeSourceProductRule', '-v0 -fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeLetMethodRule',
     extra_files(['../should_compile/PackedVecLibrary.hs']),
     multimod_compile_fail,
     ['NativeLetMethodRule', '-v0 -fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeSourceLengthFamily', req_th, compile_fail, [''])
test('NativeOpenTermLimit', normal, compile_fail, [''])
retry_chars = extra_files(['RetryCharacters.hs'])
test('NativeOpenRetryWrong', [req_interp, req_rts_linker, only_ways(['normal']), retry_chars],
     multimod_compile_fail,
     ['NativeOpenRetryWrong', '-v0 -fdefer-type-errors -Wno-partial-type-signatures ' + config.ghc_th_way_flags])
test('NativeOpenRetryUnknown', [normal, retry_chars], multimod_compile_fail,
     ['NativeOpenRetryUnknown', '-v0 -fdefer-type-errors -Wno-partial-type-signatures'])
test('NativeOpenRetryGiven', [normal, retry_chars], multimod_compile_fail,
     ['NativeOpenRetryGiven', '-v0 -Wno-partial-type-signatures'])
test('NativeOpenRetryNoGen', [normal, retry_chars], multimod_compile_fail,
     ['NativeOpenRetryNoGen', '-v0 -Wno-partial-type-signatures'])
test('NativeOpenRetrySafe', [normal, retry_chars], multimod_compile_fail,
     ['NativeOpenRetrySafe', '-v0 -Wno-partial-type-signatures'])
test('NativeOpenRetryQuote', [req_th, retry_chars], multimod_compile_fail,
     ['NativeOpenRetryQuote', '-v0 -Wno-partial-type-signatures'])
test('NativeClosedEvalSafe',
     extra_files(['ClosedLengthProducer.hs']),
     multimod_compile_fail, ['NativeClosedEvalSafe', '-v0'])
test('NativeClosedCharWildcard', normal, compile_fail, [''])
test('NativeClosedCharWrong', [req_interp, req_rts_linker, only_ways(['normal'])],
     compile_fail, [config.ghc_th_way_flags])
test('NativeClosedListsWrong',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['../should_run/NativeClosedListsLib.hs'])],
     multimod_compile_fail, ['NativeClosedListsWrong', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedListsBottom',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['../should_run/NativeClosedListsLib.hs'])],
     multimod_compile_fail, ['NativeClosedListsBottom', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedSourceMixed', normal, compile_fail, [''])
for name in ['NativeClosedSourceAmbiguous', 'NativeClosedLengthNoCast', 'NativeClosedResultDictionary']:
    test(name, [req_interp, req_rts_linker, only_ways(['normal'])],
         compile_fail, [config.ghc_th_way_flags])
test('NativeClosedComputedEmpty',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['../should_run/NativeClosedListsLib.hs'])],
     multimod_compile_fail, ['NativeClosedComputedEmpty', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedNestedKind',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['../should_run/NativeClosedListsLib.hs'])],
     multimod_compile_fail, ['NativeClosedNestedKind', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedNestedResultAmbiguous',
     [req_interp, req_rts_linker, only_ways(['normal'])],
     compile_fail, [config.ghc_th_way_flags])
for name in ['NativeClosedNestedResultDictionary', 'NativeClosedNestedResultNoCast']:
    test(name, [req_interp, req_rts_linker, only_ways(['normal']),
                extra_files(['../should_run/NativeClosedSumLib.hs'])],
         multimod_compile_fail, [name, '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedNestedMissing',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['../should_run/NativeClosedListsLib.hs', '../should_run/NativeClosedSumLib.hs'])],
     multimod_compile_fail, ['NativeClosedNestedMissing', '-v0 ' + config.ghc_th_way_flags])
for name in ['NativeClosedConstructorAmbiguous', 'NativeClosedConstructorEvidence']:
    test(name, [req_interp, req_rts_linker, only_ways(['normal']),
                extra_files(['../should_run/NativeClosedCompoundListsLib.hs'])],
         multimod_compile_fail, [name, '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedEnumKind',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['../should_run/NativeClosedEnumA.hs', '../should_run/NativeClosedEnumB.hs'])],
     multimod_compile_fail, ['NativeClosedEnumKind', '-v0 ' + config.ghc_th_way_flags])
for name in ['NativeClosedLazyParcelKind']:
    test(name, [req_interp, req_rts_linker, only_ways(['normal']),
                extra_files(['LazyParcel.hs'])],
         multimod_compile_fail, [name, '-v0 ' + config.ghc_th_way_flags])
for name in ['NativeClosedIndexedVecEmpty', 'NativeClosedSomeVecAmbiguous']:
    test(name, [req_interp, req_rts_linker, only_ways(['normal']),
                extra_files(['NativeClosedIndexFailures.hs',
                             'IndexedVec.hs'])],
         multimod_compile_fail, [name, '-v0 ' + config.ghc_th_way_flags])
for name in ['NativeClosedIndexedWrongKind', 'NativeClosedIndexedWrongValue']:
    test(name, [req_interp, req_rts_linker, only_ways(['normal']),
                extra_files(['IndexedMark.hs'])],
         multimod_compile_fail, [name, '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedWrongAlternative', [req_interp, req_rts_linker, only_ways(['normal'])],
     compile_fail, [config.ghc_th_way_flags])
test('NativeClosedSaturatedKinds',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['../should_run/NativeClosedListsLib.hs'])],
     multimod_compile_fail, ['NativeClosedSaturatedKinds', '-v0 ' + config.ghc_th_way_flags])
for test_name in ['NativeClosedSaturatedUnder', 'NativeClosedSaturatedOver']:
    test(test_name, [req_interp, req_rts_linker, only_ways(['normal'])],
         compile_fail, [config.ghc_th_way_flags])
test('NativeClosedSaturatedMissing',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['../should_run/NativeClosedListsLib.hs', '../should_run/NativeClosedSumLib.hs'])],
     multimod_compile_fail, ['NativeClosedSaturatedMissing', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedSaturatedAmbiguous',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['../should_run/NativeClosedSumLib.hs'])],
     multimod_compile_fail, ['NativeClosedSaturatedAmbiguous', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedNestedStrict',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['../should_run/NativeClosedListsLib.hs'])],
     multimod_compile_fail, ['NativeClosedNestedStrict', '-v0 ' + config.ghc_th_way_flags])
test('NativeSplitResult',
     extra_files(['../should_compile/PackedVecLibrary.hs']),
     multimod_compile_fail, ['NativeSplitResult', '-v0 -fomit-interface-pragmas'])
test('NativeSourceLengthEmpty',
     extra_files(['../should_compile/PackedVecLibrary.hs']),
     multimod_compile_fail,
     ['NativeSourceLengthEmpty', '-v0 -fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeTypeNumeralWrong',
     extra_files(['../should_compile/PackedVecLibrary.hs']),
     multimod_compile_fail,
     ['NativeTypeNumeralWrong', '-v0 -fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeMethodGiven',
     extra_files(['../should_compile/PackedVecLibrary.hs']),
     multimod_compile_fail,
     ['NativeMethodGiven', '-v0 -fdefer-type-errors -Wno-simplifiable-class-constraints -fomit-interface-pragmas'])
test('NativeClosedSumMissing',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['../should_run/NativeClosedSumLib.hs'])],
     multimod_compile_fail,
     ['NativeClosedSumMissing', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedSumLocal',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['../should_run/NativeClosedSumLib.hs'])],
     multimod_compile_fail,
     ['NativeClosedSumLocal', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedSumHidden',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['../should_run/NativeClosedSumLib.hs'])],
     multimod_compile_fail,
     ['NativeClosedSumHidden', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedSumAmbiguous',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['../should_run/NativeClosedSumLib.hs'])],
     multimod_compile_fail,
     ['NativeClosedSumAmbiguous', '-v0 ' + config.ghc_th_way_flags])

for name in ['NativeClosedComputedSiblingsAmbiguous', 'NativeClosedComputedSiblingsMismatch']:
    test(name, [req_interp, req_rts_linker, only_ways(['normal'])],
         compile_fail, [config.ghc_th_way_flags])

test('NativeClosedCallbackKinds',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['../should_run/NativeClosedCallbackLib.hs'])],
     multimod_compile_fail, ['NativeClosedCallbackKinds', '-v0 ' + config.ghc_th_way_flags])

test('NativePercentArrowQuoteUnknown', [req_th, only_ways(['normal'])],
     compile_fail, ['-fdiagnostics-show-caret'])

test('ThReifyFamilyKindMismatch',
     [req_th, req_interp, req_rts_linker, only_ways(['normal'])],
     compile_fail, [config.ghc_th_way_flags])

test('NativeTypeCaseRetainedReify', [req_th, only_ways(['normal'])],
     compile_fail, ['-fdiagnostics-show-caret ' + config.ghc_th_way_flags])
test('NativeNestedSumCaptureWrong', normal, compile_fail, [''])
test('NativeIrredIndexEvidence', normal, compile_fail, [''])
test('NativeFamilyIndexEvidence', normal, compile_fail, [''])
test('NativeRetainedSumInference', normal, compile_fail, [''])
test('NativeIndexOperandFamily', normal, compile_fail, [''])
test('NativeExprSigWrongReceiver', normal, compile_fail, [''])
test('NativeRetainedSecondColumn', normal, compile_fail, [''])
test('NativeRetainedSecondGuard', normal, compile_fail, ['-Werror=incomplete-patterns'])
test('NativeRetainedTypeWitnessMismatch', normal, compile_fail, [''])
test('NativeRetainedTypeOperandContext', normal, compile_fail, [''])
test('NativeRetainedTypeWitnessSynthesis', normal, compile_fail, [''])
test('NativeNestedSumRecursiveAlias', normal, compile_fail, [''])
test('NativeNestedSumFamilyReturn', normal, compile_fail, [''])
test('NativeNullaryForwardingLoop', normal, compile_fail, [''])
test('NativeModifierPolymorphicKind', normal, compile_fail, [''])
test('DependentHoleFits', normal, compile_fail, ['-fno-show-provenance-of-hole-fits -frefinement-level-hole-fits=2 -fabstract-refinement-hole-fits -dsuppress-uniques'])
test('DependentPolyRecHoleFits', normal, compile_fail, ['-fno-show-provenance-of-hole-fits -frefinement-level-hole-fits=2 -dsuppress-uniques'])
test('DepComposeAbstractHoleFit', normal, compile_fail, ['-frefinement-level-hole-fits=2 -fabstract-refinement-hole-fits'])
test('RetainedAppHoles', normal, compile_fail, ['-fno-show-provenance-of-hole-fits -dsuppress-uniques'])
test('NativeCalledHoleNoPanic', normal, compile_fail, ['-fno-show-valid-hole-fits'])
test('NativeHoleLaterSignedFit', normal, compile_fail, ['-fno-show-provenance-of-hole-fits'])
test('NativeEarlyHoleLaterSignedFit', normal, compile_fail, ['-fno-show-provenance-of-hole-fits'])
test('NativeSourceTypeAppFail', normal, compile_fail, [''])
test('NativeClosedFunDepTermVarFixpoint', normal, compile_fail, [''])
test('NativeNonPositiveFail', normal, compile_fail, ['-Werror=non-positive-datatypes'])
test('NativeNonPositiveHiddenFail',
     extra_files(['NativeNonPositiveHiddenProvider.hs']),
     multimod_compile_fail, ['NativeNonPositiveHiddenFail', '-v0 -Werror=non-positive-datatypes'])
test('NativeTotalityFail', normal, compile_fail, ['-Werror=non-total'])
test('NativeTotalityCoverageFail', normal, compile_fail, ['-Werror=non-total-bindings'])
test('NativeTotalityRejected', normal, compile_fail, ['-Werror=non-total'])
test('NativeTotalityRuleFail', normal, compile_fail, ['-Werror=non-total-bindings'])
test('NativeTotalityTerminating', normal, compile_fail, ['-Werror=terminating-pragmas'])
test('NativeTotalityImports',
     extra_files(['NativeTotalityImportsProv.hs', 'NativeTotalityImportsPlain.hs',
                  'NativeTotalityImportsBoot.hs', 'NativeTotalityImportsBoot.hs-boot']),
     multimod_compile_fail, ['NativeTotalityImports', '-v0'])
test('NativeLargeElimCatchAllStuck', normal, compile_fail, [''])
test('NativeClosedFusedRule', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['NativeClosedFusedRuleLib.hs'])], multi_compile_fail, [None, [('NativeClosedFusedRuleLib.hs', '')], '-O1 -fenable-rewrite-rules -fno-omit-interface-pragmas -fno-ignore-interface-pragmas -fno-worker-wrapper -fno-write-if-simplified-core ' + config.ghc_th_way_flags])
test('NativeOpenPairLinkable', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/NativeOpenPairLinkableAux.hs', '../should_run/NativeOpenPairLinkableWorker.hs', 'NativeOpenPairLinkableMixed.hs'])], multimod_compile_fail, ['NativeOpenPairLinkable', '-v0 -fenable-rewrite-rules -fno-omit-interface-pragmas -fno-write-if-simplified-core ' + config.ghc_th_way_flags])
closed_rule_files = ['NativeClosedRuleNat.hs', 'NativeClosedRuleId.hs', 'NativeClosedRuleName.hs',
                     'NativeClosedRuleOrphan.hs', 'NativeClosedRuleWrap.hs', 'NativeClosedRuleHelper.hs']
test('NativeClosedCallRule',
     [req_interp, req_rts_linker, only_ways(['normal']), extra_files(closed_rule_files)],
     multimod_compile_fail, ['NativeClosedCallRule', '-v0 -O1 ' + config.ghc_th_way_flags])
test('NativeClosedCallRuleInline',
     [req_interp, req_rts_linker, only_ways(['normal']), extra_files(closed_rule_files)],
     multimod_compile_fail, ['NativeClosedCallRuleInline', '-v0 -O1 ' + config.ghc_th_way_flags])
test('NativeClosedCallRuleLocal',
     [req_interp, req_rts_linker, only_ways(['normal']), extra_files(closed_rule_files)],
     multimod_compile_fail, ['NativeClosedCallRuleLocal', '-v0 -O1 ' + config.ghc_th_way_flags])
test('NativeTypeVariableSomeFail', normal, compile_fail, [''])
test('NativeIdentityRuleLocalO1', normal, compile_fail, ['-O1'])
test('NativeIdentityRuleImportedO1',
     [extra_files(['NativeIdentityRuleO1Prov.hs'])],
     multimod_compile_fail, ['NativeIdentityRuleImportedO1', '-v0 -O1'])
test('NativeNewtypeRetainedFieldMatch', normal, compile_fail, [''])
test('NativeNewtypeLazyRefineFail', normal, compile_fail, [''])
test('NativeNewtypeCoerceFail', normal, compile_fail, [''])
test('NativeNewtypeUnliftedFail', normal, compile_fail, [''])
test('NativeNewtypeCyclicResultFail', normal, compile_fail, [''])
test('NativeOpaqueUncertifiedCallsFail', normal, compile_fail, [''])
test('LocalClosedEvalHint', normal, compile_fail, ['-O0'])
test('NativeOpenTypeOperandsStuck', normal, compile_fail, [''])
test('NativeClosedCallRuleOperand',
     [req_interp, req_rts_linker, only_ways(['normal']), extra_files(closed_rule_files)],
     multimod_compile_fail, ['NativeClosedCallRuleOperand', '-v0 -O1 ' + config.ghc_th_way_flags])
test('NativeClosedCallRuleCallback',
     [req_interp, req_rts_linker, only_ways(['normal']), extra_files(closed_rule_files)],
     multimod_compile_fail, ['NativeClosedCallRuleCallback', '-v0 -O1 ' + config.ghc_th_way_flags])
test('NativeClosedCallRuleImporter',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(closed_rule_files + ['NativeClosedRuleProof.hs'])],
     multimod_compile_fail, ['NativeClosedCallRuleImporter', '-v0 -O1 ' + config.ghc_th_way_flags])
test('NativeClosedCallPartialTableWrong',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['../should_run/NativeClosedCallPartialTableProv.hs'])],
     multimod_compile_fail, ['NativeClosedCallPartialTableWrong', '-v0'])
test('NativeClosedComputedPair', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/ComputedPair.hs', '../should_run/ComputedPairProof.hs', '../should_run/PairProjection.hs', 'NativeClosedComputedPairAlias.hs'])], multimod_compile_fail, ['NativeClosedComputedPair', '-v0 -fomit-interface-pragmas -fno-write-if-simplified-core -fenable-rewrite-rules -Wno-inline-rule-shadowing ' + config.ghc_th_way_flags])
test('NativeRetainedFieldLazyPatternFail', normal, compile_fail, [''])
test('NativeTypeRepRetainedIndexFail', normal, compile_fail, [''])
test('NativeForEachForallOrNothingFail', normal, compile_fail, [''])
test('NativeIntLiteralsApartFail', normal, compile_fail, [''])
test('NativeIndexedScrutinisedArgFail', normal, compile_fail, [''])
test('NativeRetainedGivenCongruenceFail', normal, compile_fail, [''])
test('LateConstructorResultKindFail',
     [grep_errmsg(r'(GHC-83605|the result index cannot use this later type binder\.)', [1])],
     compile_fail, [''])
test('NativeRetainedReflGivenFail', normal, compile_fail, [''])
test('NativeRetainedReflGivenCycleFail', normal, compile_fail, [''])
test('NativeUnsupportedOptionFail',
     [req_host_target_ghc, extra_run_opts(f'"{config.libdir}"'), only_ways(['normal']),
      exit_code(1), extra_files(['NativeUnsupportedOptionTarget.hs'])],
     compile_and_run, ['-package ghc'])

# See Note [Exporting function bodies] in GHC.Tc.Gen.SourceTable.
test('NativeBodyExportTypeOnly',
     [extra_files(['../should_compile/NativeBodyExportProv.hs'])],
     multimod_compile_fail, ['NativeBodyExportTypeOnly', '-v0'])
test('NativeBodyExportH2010Fail',
     [extra_files(['../should_compile/NativeBodyExportProv.hs'])],
     multimod_compile_fail, ['NativeBodyExportH2010Fail', '-v0'])
test('NativeBodyExportSyntax', normal, compile_fail, [''])
test('NativeUnsaturatedFamilyNoExt', normal, compile_fail, [''])
test('NativeRetainedNestedListFail', normal, compile_fail, [''])
test('NativeExistsQualifiedPackFail', normal, compile_fail, [''])
test('NativeExistsQualifiedOpenFail', [only_ways(['normal']), grep_errmsg(r'(GHC-[0-9]{5})', [1])], compile_fail, [''])
test('NativeExistsLazyEvidenceFail', [only_ways(['normal']), grep_errmsg(r'(GHC-[0-9]{5})', [1])], compile_fail, [''])
test('NativeExistsTierBFail', [only_ways(['normal']), grep_errmsg(r'(GHC-[0-9]{5})', [1])], compile_fail, [''])
test('NativeBodyExportClosedFail',
     [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/NativeBodyExportClosedProv.hs'])],
     multimod_compile_fail, ['NativeBodyExportClosedFail', '-v0 ' + config.ghc_th_way_flags])
test('NativeCallSpineGivenFail', normal, compile_fail, [''])
# See Note [Nested contexts in constructor signatures without DependentTypes]
# in GHC.Rename.Module.
test('GadtNestedContextStock', normal, compile_fail, [''])
test('H98NestedForallStock', normal, compile_fail, [''])
test('NativeTableLocalInstanceFail', normal, compile_fail, [''])
test('NativeTableLocalInstanceOverlap', normal, compile_fail, [''])
test('NativeTableLocalInstanceNoDT', normal, compile_fail, [''])
test('RetainedFieldTelePredFail', normal, compile_fail, [''])
test('RetainedFieldEqCoerceFail', normal, compile_fail, [''])
test('RetainedFieldEqPromoteFail', normal, compile_fail, [''])
test('RetainedLargeElimFail', normal, compile_fail, ['-dcore-lint'])
test('MethodLargeElimIncoherent', normal, compile_fail, ['-dcore-lint'])
test('MethodLargeElimStuck',
     extra_files(['../should_compile/MethodLargeElimLib.hs']),
     multimod_compile_fail, ['MethodLargeElimStuck', '-v0 -dcore-lint'])
test('LargeElimColumnsStuck', normal, compile_fail, ['-dcore-lint'])
test('LargeElimLocalsCaptured', normal, compile_fail, ['-dcore-lint'])
test('LargeElimLocalsRecFail', normal, compile_fail, ['-dcore-lint -dstg-lint'])
test('IndexedLargeElimGadtFail', normal, compile_fail, ['-dcore-lint'])
test('IndexedLargeElimCatchAllStuck', normal, compile_fail, ['-dcore-lint'])
test('IndexedLargeElimKindFail', normal, compile_fail, ['-dcore-lint'])
test('IndexedLargeElimSiblingFail', normal, compile_fail, ['-dcore-lint -Wno-inaccessible-code -Wno-overlapping-patterns'])
test('IndexedLargeElimFixedFieldFail', normal, compile_fail, ['-dcore-lint'])
test('StrictFieldLargeElimFail', normal, compile_fail, ['-dcore-lint'])
test('StrictFieldTermTableFail',
     [extra_files(['../should_compile/StrictFieldTermTableLib.hs'])],
     multimod_compile_fail, ['StrictFieldTermTableFail', '-v0 -dcore-lint'])
test('StrictNewtypeLargeElimFail', normal, compile_fail, ['-dcore-lint'])
test('StrictDeepLargeElimFail', normal, compile_fail, ['-dcore-lint'])
test('IndexedLargeElimRetainedFail', normal, compile_fail, ['-dcore-lint'])
test('DataFamLargeElimFail',
     [extra_files(['DataFamLargeElimFailLib.hs'])],
     multimod_compile_fail, ['DataFamLargeElimFail', '-v0 -dcore-lint'])
test('DataFamTermTableFail',
     [extra_files(['../should_compile/DataFamTermTableLib.hs'])],
     multimod_compile_fail, ['DataFamTermTableFail', '-v0 -dcore-lint -dstg-lint'])
test('DataFamTermTableLocalFail', normal, compile_fail, ['-dcore-lint -dstg-lint'])
test('DataFamLargeElimConflict', normal, compile_fail, ['-dcore-lint'])
test('DataFamLargeElimLocalFail', normal, compile_fail, ['-dcore-lint'])
test('IndexedLargeElimExpandLimit', normal, compile_fail, [''])
test('IndexedLargeElimFam',
     [extra_files(['IndexedLargeElimFamLib.hs'])],
     multimod_compile_fail, ['IndexedLargeElimFam', '-v0'])
test('DependentPromoteRetainedTeleFail', normal, compile_fail, [''])
test('RetainedFieldEqPrimSigFail', normal, compile_fail, [''])
test('TerminatingMissing', normal, compile_fail, [''])
test('TerminatingLoop', normal, compile_fail, ['-freduction-depth=20'])
test('TerminatingStlcEvalMissing', normal, compile_fail, [''])
test('EarlyClosureHelperRule', normal, compile_fail, ['-O1'])
test('LateConstructorResultWrong',
     [extra_files(['../should_run/LateConstructorResultTypes.hs']),
      grep_errmsg(r'(LateConstructorResultWrong\.hs:\d+:\d+: \[GHC-83865\]|Couldn.t match type)',
                  [1])],
     multimod_compile_fail, ['LateConstructorResultWrong', ''])
test('RetainedResultTransportWrong',
     [extra_files(['../should_run/RetainedResultTransportTypes.hs']),
      grep_errmsg(r'(RetainedResultTransportWrong\.hs:\d+:\d+: \[GHC-83865\]|Couldn.t match type)',
                  [1])],
     multimod_compile_fail, ['RetainedResultTransportWrong', ''])
test('RetainedFieldLateTyPatFail', normal, compile_fail, [''])
test('RetainedFieldReqArityFail', normal, compile_fail, [''])
test('HasochismUnorderedList',
     [extra_files(['../should_run/HasochismOrderedList.hs']),
      grep_errmsg(r'(GHC-39999|LeN \(S Z\) Z)', [1])],
     multimod_compile_fail, ['HasochismUnorderedList', ''])
test('NativePreludeUserRule',
     extra_files(['NativePreludeUserRuleProv.hs']),
     multimod_compile_fail, ['NativePreludeUserRule', '-v0 -O1'])
test('NativePreludeBuildRule',
     extra_files(['NativePreludeBuildRuleProv.hs']),
     multimod_compile_fail, ['NativePreludeBuildRule', '-v0 -O1'])
test('NativePreludeLocalBuildRule', normal, compile_fail, ['-O1'])
test('NativeClosedCallBuildRule', normal, compile_fail, ['-O1'])
test('NativeClosedCallBuildRuleImported',
     extra_files(['NativePreludeBuildRuleProv.hs']),
     multimod_compile_fail, ['NativeClosedCallBuildRuleImported', '-v0 -O1'])
test('NativeReflectAccumLitRule', normal, compile_fail, ['-O1'])
test('ClosedEvalRetainedBinderFail',
     [extra_files(['ClosedEvalRetainedBinderFailDefs.hs'])],
     multimod_compile_fail, ['ClosedEvalRetainedBinderFail', '-v0 -O0'])
test('TotalityTerminatingSafeFail',
     [extra_files(['TotalityTerminatingSafeFailProv.hs'])],
     multimod_compile_fail, ['TotalityTerminatingSafeFail', '-v0 -fwrite-interface -fwrite-totality -Werror=non-total -Werror=terminating-pragmas'])
test('TotalityWellFoundedAccFail', normal, compile_fail, ['-Werror=non-total'])
test('TotalityHoRecSoundnessFail', normal, compile_fail, [''])
test('TotalityClassPositivityFail', normal, compile_fail, ['-fmax-errors=20'])
test('TotalityClassPositivityModFail',
     [extra_files(['TotalityClassPositivityModFailClass.hs', 'TotalityClassPositivityModFailInst.hs'])],
     multimod_compile_fail, ['TotalityClassPositivityModFail', '-v0 -fwrite-interface -fwrite-totality'])
test('TotalityTypeEqualityEvidenceFail', normal, compile_fail, [''])
test('TotalityLaterInstanceFail',
     [extra_files(['TotalityLaterInstanceFailDecls.hs', 'TotalityLaterInstanceFailK.hs',
                   'TotalityLaterInstanceFailF.hs', 'TotalityLaterInstanceFailG.hs'])],
     multimod_compile_fail, ['TotalityLaterInstanceFail', '-v0 -fwrite-interface -fwrite-totality'])
test('TotalityFamilyCycleFail',
     [extra_files(['TotalityFamilyCycleFailFams.hs', 'TotalityFamilyCycleFailA.hs',
                   'TotalityFamilyCycleFailB.hs', 'TotalityFamilyCycleFailC.hs'])],
     multimod_compile_fail, ['TotalityFamilyCycleFail', '-v0 -fwrite-interface -fwrite-totality'])
test('TotalityBootAbstractFail',
     [extra_files(['TotalityBootAbstractFail.hs-boot', 'TotalityBootAbstractFailT.hs'])],
     multimod_compile_fail, ['TotalityBootAbstractFail', '-v0 -fwrite-interface -fwrite-totality'])
test('TotalityLargeProjectionDiagFail', normal, compile_fail, ['-O0 -fmax-errors=20'])
test('TotalityLargeProjectionFail', normal, compile_fail, ['-O0 -fmax-errors=20'])
test('TotalityLargeProjectionOpenFail', normal, compile_fail, ['-O0 -fmax-errors=20'])
test('TotalityLawfulInstancesFail', normal, compile_fail, ['-O0 -fmax-errors=20'])
test('TotalityOpenFamilyClassFail', normal, compile_fail, ['-fmax-errors=20'])
test('TotalityOpenFamilyModFail',
     [extra_files(['TotalityOpenFamilyModFailClass.hs', 'TotalityOpenFamilyModFailA.hs',
                   'TotalityOpenFamilyModFailB.hs', 'TotalityOpenFamilyModFailLate.hs'])],
     multimod_compile_fail, ['TotalityOpenFamilyModFail', '-v0 -fwrite-interface -fwrite-totality'])
test('TotalityOpenFamilyBootFail',
     [extra_files(['TotalityOpenFamilyBootFailBox.hs-boot', 'TotalityOpenFamilyBootFailBox.hs',
                   'TotalityOpenFamilyBootFailInst.hs',
                   'TotalityOpenFamilyModFailClass.hs'])],
     multimod_compile_fail, ['TotalityOpenFamilyBootFail', '-v0 -fwrite-interface -fwrite-totality'])
test('TotalitySoundnessBypassesFail',
     [grep_errmsg(r'(Binding .boom(?:List|AppDo|Line). has a TOTAL pragma, but could not be verified as total)', [1])],
     compile_fail, [''])
test('TotalityOccursFail', normal, compile_fail, ['-XGHC2024 -dcore-lint -dstg-lint'])
test('TotalityNestedEqFail', normal, compile_fail, ['-XGHC2024 -dcore-lint -dstg-lint'])
test('TotalityPragmasFail', normal, compile_fail, [''])
test('TotalityPartialCallerFail', normal, compile_fail, ['-Werror=non-total'])
test('TotalityInstancesFail',
     [extra_files(['TotalityInstancesFailUnchecked.hs'])],
     multimod_compile_fail, ['TotalityInstancesFail', '-v0'])
test('TotalityDependentMatchFail', normal, compile_fail, ['-Werror=non-total'])
test('CheckZappedRednFail', normal, compile_fail, ['-O0 -dcore-lint'])
test('RetainedAppBracesParseFail', normal, compile_fail, [''])
test('DataFamilyDepMatchWrongBranch', normal, compile_fail, [''])
test('PromotedRetainedStrictFail', normal, compile_fail, [''])
test('DependentUninterpMismatchFail',
     [only_ways(['normal']), grep_errmsg(r'Couldn.t match type')],
     compile_fail, ['-O0'])
test('NativePromoteClassMissingInst', [grep_errmsg(r'(GHC-39999)', [1])], compile_fail, [''])
test('NativePromoteClassWrongLen', [grep_errmsg(r'(GHC-83865)', [1])], compile_fail, [''])
test('NativePromoteClassUncertified', [grep_errmsg(r'(GHC-83865)', [1])], compile_fail, [''])
test('NativePromoteClassGivenShadow', [grep_errmsg(r'(GHC-83865)', [1])], compile_fail, ['-Wno-simplifiable-class-constraints'])
test('NativePromoteClassSuperShadow', [grep_errmsg(r'(GHC-83865)', [1])], compile_fail, ['-Wno-simplifiable-class-constraints'])
test('UninterpDepFunFailKind', [grep_errmsg(r'(GHC-[0-9]{5})', [1])], compile_fail, [''])
test('UninterpDepFunFailIndexMismatch', [grep_errmsg(r'(GHC-[0-9]{5})', [1])], compile_fail, [''])
test('PatSynVisForAllFailArity', [grep_errmsg(r'(\[GHC-[0-9]{5}\])', [1])], compile_fail, [''])
test('PatSynVisForAllFailNoSig', [grep_errmsg(r'(\[GHC-[0-9]{5}\])', [1])], compile_fail, [''])
test('PatSynVisForAllFailUnboundEx', [grep_errmsg(r'(\[GHC-[0-9]{5}\])', [1])], compile_fail, [''])
test('PatSynVisForAllFailInfix', [grep_errmsg(r'(\[GHC-[0-9]{5}\])', [1])], compile_fail, [''])
test('PatSynVisForAllFailRecord', [grep_errmsg(r'(\[GHC-[0-9]{5}\])', [1])], compile_fail, [''])
test('PatSynVisForAllFailMismatch', [grep_errmsg(r'(\[GHC-[0-9]{5}\])', [1])], compile_fail, [''])
test('PatSynVisForAllFailMissingVisTyArg', [grep_errmsg(r'(\[GHC-[0-9]{5}\])', [1])], compile_fail, [''])
test('PatSynVisForAllFailVisTyArgBoundAsTerm', [grep_errmsg(r'(\[GHC-[0-9]{5}\])', [1])], compile_fail, [''])
test('DependentUnliftedKindsMismatch',
     [only_ways(['normal']), grep_errmsg(r'(GHC-[0-9]{5})', [1])],
     compile_fail, [''])
test('DependentPromotedLiteralsFail',
     [only_ways(['normal']), grep_errmsg(r'(GHC-[0-9]{5})', [1])],
     compile_fail, [''])
test('VisibleClassVarsNoExt', [grep_errmsg(r'(GHC-94426)', [1])], compile_fail, [''])
test('VisibleClassVarsOutsideClass', [grep_errmsg(r'(GHC-87866)', [1])], compile_fail, [''])
test('VisibleClassVarsBadHeader', [grep_errmsg(r'(\[GHC-86267\])', [1])], compile_fail, [''])
test('VisibleClassVarsDepOrder', [grep_errmsg(r'(\[GHC-86267\])', [1])], compile_fail, [''])
test('VisibleClassVarsBadInst', [grep_errmsg(r'(\[GHC-86267\])', [1])], compile_fail, [''])
test('VisibleClassVarsBadCall', [grep_errmsg(r'(GHC-95781)', [1])], compile_fail, [''])
test('VisibleClassVarsBadDefaultSig', [grep_errmsg(r'(\[GHC-86267\])', [1])], compile_fail, [''])
test('TypeableUnliftedKindFail', [only_ways(['normal']), grep_errmsg(r'(GHC-39999)', [1])], compile_fail, [''])
test('HomEqRuleHetWanted', [grep_errmsg(r'(GHC-53522)', [1])], compile_fail, ['-Werror=rule-lhs-equalities'])
test('HomEqQCHetWanted', [grep_errmsg(r'(GHC-18872)', [1])], compile_fail, [''])
test('NativePromoteClassCrossImplShadow', [grep_errmsg(r'(GHC-83865)', [1])], compile_fail, [''])
test('VisibleClassVarsBootMismatch',
     [extra_files(['VisibleClassVarsBootMismatch.hs', 'VisibleClassVarsBootMismatch.hs-boot', 'VisibleClassVarsBootMismatch_aux.hs']),
      grep_errmsg(r'(GHC-15843)', [1])],
     multimod_compile_fail, ['VisibleClassVarsBootMismatch_aux.hs', '-v0'])
test('VisibleClassVarsDepTypesNoExt', [grep_errmsg(r'(GHC-94426)', [1])], compile_fail, [''])
test('BareTopLevelConstantWithheldFail',
     [only_ways(['normal']), extra_files(['BareTopLevelConstantWithheldFailDef.hs']), grep_errmsg(r'(GHC-[0-9]{5})', [1])],
     multimod_compile_fail, ['BareTopLevelConstantWithheldFail', '-v0 -O2'])
test('OpenTypeEvalO0WithheldFail',
     [only_ways(['normal']), extra_files(['OpenTypeEvalO0WithheldFailDef.hs']), grep_errmsg(r'(GHC-[0-9]{5})', [1])],
     multimod_compile_fail, ['OpenTypeEvalO0WithheldFail', '-v0 -O0'])
test('BareTopLevelConstantNonTotalFail',
     [only_ways(['normal']), grep_errmsg(r'(GHC-[0-9]{5})', [1])],
     compile_fail, ['-freduction-depth=20'])
test('UnverifiedUserRuleLocalFail',
     [only_ways(['normal']), grep_errmsg(r'(GHC-[0-9]{5})', [1])],
     compile_fail, ['-O2'])
test('LocalOrdDefaultRule',
     [only_ways(['normal']), grep_errmsg(r'(GHC-[0-9]{5})', [1])],
     compile_fail, ['-O2'])
test('ScopedGadtWrongEvidence',
     [extra_files(['../should_run/NativeScopedRigidHeaderProvider.hs']),
      grep_errmsg(r'(GHC-[0-9]{5})', [1])],
     multimod_compile_fail, ['ScopedGadtWrongEvidence', '-v0'])
test('UnverifiedUserRuleTransitiveFail',
     [only_ways(['normal']), grep_errmsg(r'(GHC-[0-9]{5})', [1])],
     compile_fail, ['-O2'])
test('NativePromoteClassPolySubShadow', [grep_errmsg(r'(GHC-83865)', [1])], compile_fail, ['-Wno-simplifiable-class-constraints'])
test('NativePromoteClassPolyUncertSub', [grep_errmsg(r'(GHC-83865)', [1])], compile_fail, [''])
test('NativePromoteClassMultiAmbig', [grep_errmsg(r'(GHC-83605)', [1])], compile_fail, [''])
test('NativePromoteClassMultiWrongLen', [grep_errmsg(r'(GHC-83865)', [1])], compile_fail, [''])
test('NativePromoteClassSubMismatch',
     [extra_files(['NativePromoteClassSubMismatchProvider.hs']), grep_errmsg(r'(GHC-83865)', [1])],
     multimod_compile_fail, ['NativePromoteClassSubMismatch', '-v0'])
test('DepFunMultDictMapFail', [grep_errmsg(r'(GHC-39999)', [1])], compile_fail, ['-dcore-lint'])
test('ConstrainedFamSuperclassFail', [grep_errmsg(r'(GHC-90647)', [1])], compile_fail, [''])
test('ConstrainedFamDerivingFail', [grep_errmsg(r'(GHC-39999)', [1])], compile_fail, [''])
test('DataFamInstPromotedCoVarFail', [only_ways(['normal']), grep_errmsg(r'(GHC-83605)', [1])], compile_fail, [''])
test('TypeableConstraintKindFail', [only_ways(['normal']), grep_errmsg(r'(GHC-39999)', [1])], compile_fail, [''])
test('NegZeroIfacePprFail', [only_ways(['normal']), grep_errmsg(r'(Expected: Proxy \(-0\.0\))', [1])], compile_fail, [''])
test('LinearDepCaseDupFail', [grep_errmsg(r'(GHC-18872)', [1])], compile_fail, [''])
test('HandWrittenEqNoFabricateFail',
     [only_ways(['normal']), extra_files(['HandWrittenEqNoFabricateFailProv.hs']),
      grep_errmsg(r'(GHC-[0-9]{5})', [1])],
     multimod_compile_fail, ['HandWrittenEqNoFabricateFail', '-v0 -O0'])
test('LocalInstWorkerRuleFail',
     [only_ways(['normal']), grep_errmsg(r'(GHC-[0-9]{5})', [1])],
     compile_fail, ['-O1'])
test('LoopingUserRuleFail',
     [only_ways(['normal']), grep_errmsg(r'(GHC-[0-9]{5})', [1])],
     compile_fail, ['-O2'])
test('MutualCycleRuleFail',
     [only_ways(['normal']), grep_errmsg(r'(GHC-[0-9]{5})', [1])],
     compile_fail, ['-O2'])
test('WithheldBodyCallbackFail',
     [only_ways(['normal']), extra_files(['WithheldBodyCallbackFailDef.hs']),
      grep_errmsg(r'(GHC-[0-9]{5})', [1])],
     multimod_compile_fail, ['WithheldBodyCallbackFail', '-v0 -O1'])
test('ImportedAliasRuleFail',
     [only_ways(['normal']), extra_files(['ImportedAliasRuleFailProv.hs']),
      grep_errmsg(r'(GHC-[0-9]{5})', [1])],
     multimod_compile_fail, ['ImportedAliasRuleFail', '-v0 -O1'])
test('TotalityPositivityHolesFail',
     [grep_errmsg(r'(Datatype .(?:Loop|ExistsLoop|R|Bad|Evil). is not strictly positive)', [1])],
     compile_fail, ['-Werror=non-positive-datatypes'])
test('TotalityHigherOrderPositivityFail',
     [grep_errmsg(r'(Datatype .(?:BadNegCont|BadSelfApp|BadApplyEq|BadWrappedCompound|BadRiskyTheta|BadHigherKindList). is not strictly positive)', [1])],
     compile_fail, ['-Werror=non-positive-datatypes'])
test('TotalityKindPolyIndexNegFail',
     [grep_errmsg(r'(Datatype .(?:RPoly|RecBadBox|RecBadAny|BadC|RecBadC|BadHK|BadNegUse|BadEx|RecBadDict|RecSwap|RecHide|RecSmuggle|REquiv|REquivC|RDirectEquiv|RecTripleNeg|RecFunRes|RecSwapBB|RecSmuggleBB). is not strictly positive)', [1])],
     compile_fail, ['-Werror=non-positive-datatypes'])
test('TotalitySoundnessHolesFail',
     [grep_errmsg(r'(Binding .(?:defaultPartialBypass|aliasBypass|addrPrimBypass|ruleClassOpBypass|largeElimCallBypass). has a TOTAL pragma, but could not be verified as total)', [1])],
     compile_fail, ['-O1'])
test('TotalityBadTagToEnumFail',
     [grep_errmsg(r'(Binding .(?:badIsTrue|badTagToEnum). has a TOTAL pragma, but could not be verified as total)', [1])],
     compile_fail, ['-O0'])
test('TotalityMutualEqCycleFail',
     [grep_errmsg(r'(Binding .(?:badEqA|badEqB|badSwapA|badSwapB). has a TOTAL pragma, but could not be verified as total)', [1])],
     compile_fail, ['-O0'])
test('TotalityAbsBindsJoinFail',
     [grep_errmsg(r'(Binding .(?:badSelfRecEscape|badTopEscape|badPolyNonDec|badRefutableDo|badNestedRefutableDo). has a TOTAL pragma, but could not be verified as total)', [1])],
     compile_fail, ['-O0 -Werror=non-total'])
test('TotalityParametricCallbacksFail',
     [grep_errmsg(r'(Binding .(?:badEndo|badProducer|badNewtypeLoop|badFreshList|badGadtSneaky|badTypeable|badPartialComb|badTrulyPartialComb|badScanLike|badNonTotalComb|badUnderAppliedCb). has a TOTAL pragma, but could not be verified as total)', [1])],
     compile_fail, ['-O0 -Werror=non-total'])
test('VisibleClassVarsWildcardsFail', [grep_errmsg(r'(\[GHC-86267\])', [1])], compile_fail, [''])
test('NativePromotedClassHeaderWrong',
     [extra_files(['../should_run/NativePromotedClassHeaderProvider.hs']),
      grep_errmsg(r'(GHC-[0-9]{5})', [1])],
     multimod_compile_fail, ['NativePromotedClassHeaderWrong', '-v0 -dcore-lint -dstg-lint'])
test('NativeScopedRequiredHeaderAmbiguous',
     [extra_files(['../should_run/NativeScopedRequiredHeaderProvider.hs']),
      grep_errmsg(r'(GHC-[0-9]{5})', [1])],
     multimod_compile_fail, ['NativeScopedRequiredHeaderAmbiguous', '-v0 -dcore-lint -dstg-lint'])
test('NativeScopedRequiredHeaderWrong',
     [extra_files(['../should_run/NativePromotedClassHeaderProvider.hs']),
      grep_errmsg(r'(GHC-[0-9]{5})', [1])],
     multimod_compile_fail, ['NativeScopedRequiredHeaderWrong', '-v0 -dcore-lint -dstg-lint'])
for test_name in ['NativeScopedRigidHeaderAmbiguous', 'NativeScopedRigidHeaderMissing',
                  'NativeScopedRigidHeaderWrong', 'NativeScopedRigidHeaderWrongInferred']:
    test(test_name,
         [extra_files(['../should_run/NativeScopedRigidHeaderProvider.hs']),
          grep_errmsg(r'(GHC-[0-9]{5})', [1])],
         multimod_compile_fail, [test_name, '-v0 -dcore-lint -dstg-lint'])
test('PatSynVisForAllFailTypeNoExt', [grep_errmsg(r'(\[GHC-47007\])', [1])], compile_fail, [''])
test('PatSynVisForAllFailTypeTerm', [grep_errmsg(r'(\[GHC-70206\])', [1])], compile_fail, [''])
test('PatSynVisForAllLateAmbiguous', [grep_errmsg(r'(\[GHC-83607\])', [1])], compile_fail, [''])
test('PatSynVisForAllLateScopeFail', normal, compile_fail, [''])
test('PatSynVisForAllLateUnboundExFail', normal, compile_fail, [''])
test('PatSynVisForAllFailDupAt', [grep_errmsg(r'(\[GHC-10498\])', [1])], compile_fail, [''])
test('PatSynVisForAllFailAtNoExt', [grep_errmsg(r'(\[GHC-78249\])', [1])], compile_fail, [''])
test('CseListLitFinalCoreRuleFail',
     [only_ways(['normal']), extra_files(['CseListLitFinalCoreRuleProv.hs']),
      grep_errmsg(r'(\[GHC-83605\])', [1])],
     multimod_compile_fail, ['CseListLitFinalCoreRuleFail', '-v0 -O2 -Wno-inline-rule-shadowing'])

for form, macro in [('If', 'IF'), ('Left', 'LEFT'), ('Right', 'RIGHT'),
                    ('Case', 'CASE'), ('Cases', 'CASES'),
                    ('OrderedCases', 'ORDERED_CASES')]:
    test('NativePromotedSugarWrong' + form,
         [only_ways(['normal']), extra_files(['NativePromotedSugarWrong.hs']),
          use_specs({'stderr': 'NativePromotedSugarWrong.stderr'}),
          grep_errmsg(r'(GHC-[0-9]{5})', [1])],
         multimod_compile_fail, ['NativePromotedSugarWrong', '-DWRONG_' + macro])

test('NativeAppliedLambdaUnusedKind',
     [only_ways(['normal']), grep_errmsg(r'(GHC-[0-9]{5})', [1])],
     compile_fail, [''])

test('NativePromotedSugarWrongCaseArity',
     [only_ways(['normal']), extra_files(['NativePromotedSugarWrong.hs']),
      grep_errmsg(r'(Type-level lambda-cases alternatives must have the same positive arity\.)', [1])],
     multimod_compile_fail, ['NativePromotedSugarWrong', '-DWRONG_CASE_ARITY'])

test('NativePromotedSugarDisabled',
     [only_ways(['normal']),
      grep_errmsg(r'(NativePromotedSugarDisabled\.hs:4:[0-9]+:|Type-level if requires -XDependentTypes\.)', [1])],
     compile_fail, [''])
test('NativePromotedSugarNoLambdaCase',
     [only_ways(['normal']), grep_errmsg(r'(GHC-[0-9]{5})', [1])],
     compile_fail, [''])

test('NativePromotedSugarIfSemis',
     [only_ways(['normal']), grep_errmsg(r'(\[GHC-[0-9]{5}\])', [1])],
     compile_fail, [''])

for form, macro in [('Range', 'RANGE'), ('Comprehension', 'COMPREHENSION'),
                    ('NeutralGuard', 'NEUTRAL_GUARD')]:
    test('NativePromotedListSugarWrong' + form,
         [only_ways(['normal']), extra_files(['NativePromotedListSugarWrong.hs']),
          use_specs({'stderr': 'NativePromotedSugarWrong.stderr'}),
          grep_errmsg(r'(GHC-[0-9]{5})', [1])],
         multimod_compile_fail, ['NativePromotedListSugarWrong', '-DWRONG_' + macro])

test('NativePromotedNestedComprehensionDefault',
     [only_ways(['normal']), grep_errmsg(r'(GHC-[0-9]{5})', [1])],
     compile_fail, [''])

test('NativeMillerCapturedEtaOrder',
     [grep_errmsg(r'(\[GHC-25897\]|In the expression: Refl)', [1])],
     compile_fail, [''])
test('NativeNegativeNumeralWrong',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['../should_run/SignedNumeral.hs']),
      grep_errmsg(r"(Couldn.t match type .2. with .3.)", [1])],
     multimod_compile_fail, ['NativeNegativeNumeralWrong', config.ghc_th_way_flags])

test('TypeLambdaWrongDependentKind', [grep_errmsg(r'(GHC-83865)', [1])], compile_fail, [''])
test('TypeLambdaInferredWrongArgument', [grep_errmsg(r'(GHC-83865)', [1])], compile_fail, [''])

test('OpenRegisteredNumeralOutOfBounds',
     [extra_files(['../should_compile/OpenRegisteredNumerals.hs']),
      grep_errmsg(r'(GHC-64725|Fin literal out of bounds)', [1])],
     multimod_compile_fail, ['OpenRegisteredNumeralOutOfBounds', '-v0'])
test('OpenRegisteredNumeralUnmatched',
     [grep_errmsg(r'(GHC-83865)', [1])], compile_fail, [''])
test('NativeOverloadedTextWrong', [grep_errmsg(r"(Couldn't match type)", [1])],
     compile_fail, ['-package text'])
test('NativePolymorphicNegativeNumeralWrong',
     [only_ways(['normal']), grep_errmsg(r"(Couldn't match type)", [1]),
      extra_files(['../should_compile/NativePolymorphicNegativeNumeralProvider.hs'])],
     multimod_compile_fail, ['NativePolymorphicNegativeNumeralWrong', '-v0 -fno-zap-coercions'])
test('ClosedEvalNestedNumeralWrong',
     [only_ways(['normal']), grep_errmsg(r'(GHC-83865)', [1]),
      extra_files(['../should_compile/ClosedEvalNestedNumeralProvider.hs'])],
     multimod_compile_fail, ['ClosedEvalNestedNumeralWrong', '-v0'])

# These diagnostics print TH Names directly, outside -dsuppress-uniques.
def normalise_malformed_th_name(s):
    return re.sub(r'(Malformed type (?:IndexVarT|VarT) (?:b|flag)_)\d+\b',
                  r'\1<unique>', s)

# Keep the different generated binders named pair distinct.
def normalise_type_let_binders(s):
    indices = {}

    def occurrence(m):
        index = indices.setdefault(m.group(0), len(indices))
        return f'{m.group(1)}_{index}'

    return re.sub(r'\b(b|pair|_)_a[0-9A-Za-z]+\b', occurrence, s)

test('NativeMapWitnessInferenceFail', extra_files(['../should_run/NativeMapWitnessLib.hs']), multimod_compile_fail, ['NativeMapWitnessInferenceFail', '-v0'])
test('NativeOpenIdentityStrictFail', extra_files(['../should_run/OpenAlias.hs', '../should_run/OpenProducer.hs', 'NativeOpenIdentityOmitted.hs']), multimod_compile_fail, ['NativeOpenIdentityStrictFail', '-v0'])
test('NativeOpenIdentityBodyFail', extra_files(['../should_run/OpenAlias.hs', '../should_run/OpenProducer.hs', '../should_run/RuntimeOrdering.hs']), multimod_compile_fail, ['NativeOpenIdentityBodyFail', '-v0'])
test('NativeOpenIdentityRuleFail', normal, compile_fail, [''])
test('NativeStructuralCountdownFail', extra_files(['../should_run/NativeStructuralCountdownLib.hs']), multimod_compile_fail, ['NativeStructuralCountdownFail', '-v0'])
test('NativeGadtImplicitSourceWrongFail', extra_files(['../should_run/NativeGadtImplicitSourceDep.hs', '../should_run/NativeGadtImplicitSourceNoReq.hs']), multimod_compile_fail, ['NativeGadtImplicitSourceWrongFail', '-v0'])
test('NativeOrdinaryGadtSourceFail', extra_files(['../should_run/NativeOrdinaryGadtSourceTree.hs']), multimod_compile_fail, ['NativeOrdinaryGadtSourceFail', '-v0'])
test('NativeOrdinaryGadtSourceLazyTupleFail', extra_files(['../should_run/NativeOrdinaryGadtSourceTree.hs']), multimod_compile_fail, ['NativeOrdinaryGadtSourceLazyTupleFail', '-v0 -dsuppress-uniques'])
test('NativeCheckedClosureFail', extra_files(['../should_run/NativeCheckedClosureProvider.hs', '../should_run/NativeCheckedClosureDoubleProvider.hs', '../should_run/NativeCheckedClosureDoubleNamed.hs', '../should_run/NativeCheckedLookupProvider.hs', '../should_run/NativeCheckedPlugSubstUProvider.hs']), multimod_compile_fail, ['NativeCheckedClosureFail', '-v0 -fwrite-source-equations -fomit-interface-pragmas'])
test('NativeCheckedClosureRulesFail', extra_files(['../should_run/NativeCheckedClosureProvider.hs', '../should_run/NativeCheckedClosureDoubleNamed.hs', '../should_run/NativeCheckedLookupProvider.hs', '../should_run/NativeCheckedPlugSubstUProvider.hs', '../should_run/NativeCheckedClosureNamedSubstProvider.hs']), multimod_compile_fail, ['NativeCheckedClosureRulesFail', '-v0 -fwrite-source-equations -fomit-interface-pragmas'])
test('NativeCheckedClosureWithheldFail', extra_files(['NativeCheckedClosureHiddenProvider.hs']), multimod_compile_fail, ['NativeCheckedClosureWithheldFail', '-v0'])
test('NativeCheckedClosureLocalBodyFail', normal, compile, [''])
test('NativeLocalBooleanResultFail', extra_files(['../should_run/NativeLocalBooleanResultLib.hs']), multimod_compile_fail, ['NativeLocalBooleanResultFail', '-v0'])
test('NativeLocalBooleanResultRuleFail', normal, compile_fail, [''])
test('NativeKeyTreeSpliceScopeFail', req_th, compile_fail, [''])
test('NativeKeyTreeBadWorkerFail', normal, compile_fail, [''])
test('NativeImportedFamilyCycleFail', extra_files(['../should_run/ImportedFamilyProvider.hs']), multimod_compile_fail, ['NativeImportedFamilyCycleFail', '-v0'])
test('NativeImportedFamilyAssocCycleFail', normal, compile_fail, [''])
test('NativeImportedFamilyStrictFail', extra_files(['../should_run/ImportedFamilyProvider.hs']), multimod_compile_fail, ['NativeImportedFamilyStrictFail', '-v0'])
test('NativeImportedFamilyRuleFail', extra_files(['../should_run/ImportedFamilyProvider.hs']), multimod_compile_fail, ['NativeImportedFamilyRuleFail', '-v0'])
test('NativeOpenConstructorStrictFail', extra_files(['../should_run/OpenConstructorWorker.hs']), multimod_compile_fail, ['NativeOpenConstructorStrictFail', '-v0'])
test('NativeOpenConstructorFail', extra_files(['../should_run/OpenConstructorWorker.hs', '../should_run/SpineWorker.hs', '../should_run/NativeOpenConstructorResiduals.hs']), multimod_compile_fail, ['NativeOpenConstructorFail', '-v0'])
test('NativeOpenConstructorMarkerKindFail', extra_files(['../should_run/NativeOpenConstructorLargerWorker.hs']), multimod_compile_fail, ['NativeOpenConstructorMarkerKindFail', '-v0'])
test('NativeOpenConstructorRuleFail', extra_files(['../should_run/OpenConstructorWorker.hs']), multimod_compile_fail, ['NativeOpenConstructorRuleFail', '-v0'])
test('NativeOpenConstructorStrictFieldFail', extra_files(['NativeOpenConstructorStrictWorker.hs']), multimod_compile_fail, ['NativeOpenConstructorStrictFieldFail', '-v0'])
test('NativeOpenConstructorHelpersRigidFail', extra_files(['../should_run/NativeOpenIndexedSubstSyntax.hs']), multimod_compile_fail, ['NativeOpenConstructorHelpersRigidFail', '-v0'])
test('NativeOpenConstructorHelpersFail', extra_files(['../should_run/SpineWorker.hs', '../should_run/NativeOpenConstructorHelpersResidual.hs', '../should_run/NativeOpenIndexedSubstSyntax.hs']), multimod_compile_fail, ['NativeOpenConstructorHelpersFail', '-v0'])
test('NativeOpenConstructorHelpersRuleFail', extra_files(['../should_run/SpineWorker.hs', '../should_run/NativeOpenConstructorHelpersResidual.hs', '../should_run/NativeOpenConstructorHelpersProvider.hs', '../should_run/NativeOpenConstructorHelpersBridge.hs', '../should_run/NativeOpenIndexedSubstSyntax.hs']), multimod_compile_fail, ['NativeOpenConstructorHelpersRuleFail', '-v0'])
test('NativeOpenBuildFail', extra_files(['../should_run/OpenBuildWorker.hs', '../should_run/OpenBuildSource.hs']), multimod_compile_fail, ['NativeOpenBuildFail', '-v0'])
test('NativeOpenBuildRuleFail', extra_files(['../should_run/OpenBuildWorker.hs', '../should_run/OpenBuildSource.hs']), multimod_compile_fail, ['NativeOpenBuildRuleFail', '-v0'])
test('NativeOpenMapMissingCallbackFail', extra_files(['../should_run/OpenMapWorker.hs', 'NativeOpenMapForward.hs']), multimod_compile_fail, ['NativeOpenMapMissingCallbackFail', '-v0 -fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeOpenMapRuleFail', extra_files(['../should_run/OpenMapWorker.hs', '../should_run/OpenMapSource.hs', '../should_run/SpineWorker.hs', '../should_run/ClosedTableLibrary.hs']), multimod_compile_fail, ['NativeOpenMapRuleFail', '-v0'])
test('NativeBinaryEnumDemandFail', extra_files(['../should_run/NativeBinaryEnumCert.hs', '../should_run/NativeBinaryEnumPrefix.hs']), multimod_compile_fail, ['NativeBinaryEnumDemandFail', '-v0 -fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeBinaryEnumStrictModFail', extra_files(['NativeBinaryEnumImplicitStrict.hs']), multimod_compile_fail, ['NativeBinaryEnumStrictModFail', '-v0 -fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeBinaryEnumRuleFail', extra_files(['../should_run/NativeBinaryEnumCert.hs', '../should_run/NativeBinaryEnumPrefix.hs']), multimod_compile_fail, ['NativeBinaryEnumRuleFail', '-v0'])
test('NativeClosedMethodApartnessMatchFail', [req_interp, req_rts_linker, extra_files(['../should_run/NativeClosedMethodApartnessOperand.hs', '../should_run/NativeClosedMethodApartnessOrigin.hs', '../should_run/NativeClosedMethodApartnessObserved.hs'])], multimod_compile_fail, ['NativeClosedMethodApartnessMatchFail', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedMethodApartnessCoarseFail', [req_interp, req_rts_linker, extra_files(['../should_run/NativeClosedMethodApartnessOperand.hs', '../should_run/NativeClosedMethodApartnessOrigin.hs'])], multimod_compile_fail, ['NativeClosedMethodApartnessCoarseFail', '-v0 ' + config.ghc_th_way_flags])
test('NativeClosedMethodApartnessCallbackFail', [req_interp, req_rts_linker, extra_files(['../should_run/NativeClosedMethodApartnessOperand.hs', '../should_run/NativeClosedMethodApartnessOrigin.hs'])], multimod_compile_fail, ['NativeClosedMethodApartnessCallbackFail', '-v0 ' + config.ghc_th_way_flags])
test('NativeOpenInstalledDropWhileFail', extra_files(['../should_run/PreludeMapLengthSize.hs', '../should_run/PreludeMapLengthSource.hs', '../should_run/PreludeAppendLengthSource.hs', '../should_run/PreludeFilterSource.hs', '../should_run/PreludeFilterLengthProof.hs', '../should_run/PreludeFilterRuntime.hs', '../should_run/PreludeFilterAppendProof.hs', '../should_run/PreludeTakeWhile.hs', '../should_run/PreludeDropWhileSource.hs', '../should_run/PreludeSpanSource.hs']), multimod_compile_fail, ['NativeOpenInstalledDropWhileFail', '-v0'])
test('NativeOpenFilterCutoffFail', extra_files(['../should_run/PreludeMapLengthSize.hs', '../should_run/PreludeMapLengthSource.hs', '../should_run/PreludeFilterSource.hs', '../should_run/PreludeFilterLengthProof.hs', '../should_run/PreludeFilterRuntime.hs', '../should_run/PreludeFilterCutoff.hs']), multimod_compile_fail, ['NativeOpenFilterCutoffFail', '-v0'])
test('NativeOpenConcreteGuardedListCallbackFail', extra_files(['../should_run/ConcreteGuardedList.hs', '../should_run/ConcreteGuardedListSource.hs']), multimod_compile_fail, ['NativeOpenConcreteGuardedListCallbackFail', '-v0'])
test('NativeOpenInstalledAppendFail', extra_files(['../should_run/PreludeMapLengthSize.hs', '../should_run/PreludeMapLengthSource.hs', '../should_run/PreludeMapLengthProof.hs', '../should_run/PreludeAppendLengthSource.hs', '../should_run/PreludeMapCompositionSource.hs']), multimod_compile_fail, ['NativeOpenInstalledAppendFail', '-v0'])
test('NativeOpenInstalledReverseHiddenFail', normal, compile_fail, [''])
test('NativeOpenInstalledReverseProofFail', extra_files(['../should_run/PreludeMapLengthSize.hs', '../should_run/PreludeMapLengthSource.hs', '../should_run/PreludeMapLengthProof.hs', '../should_run/PreludeAppendLengthSource.hs', '../should_run/PreludeReverseLengthSource.hs']), multimod_compile_fail, ['NativeOpenInstalledReverseProofFail', '-v0 -fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeOpenInstalledReverseBadWorkersFail', extra_files(['../should_run/NativeOpenInstalledReverseProducer.hs']), multimod_compile_fail, ['NativeOpenInstalledReverseBadWorkersFail', '-v0 -fwrite-source-equations -fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeLocalListAccumulatorFail', extra_files(['../should_run/NativeLocalListAccumulatorLib.hs', '../should_run/NativeLocalListAccumulatorRevSource.hs']), multimod_compile_fail, ['NativeLocalListAccumulatorFail', '-v0'])
test('NativeLocalListAccumulatorStagingFail', extra_files(['NativeLocalListAccumulatorStrict.hs']), multimod_compile_fail, ['NativeLocalListAccumulatorStagingFail', '-v0'])
test('NativeLocalListAccumulatorRuleFail', extra_files(['../should_run/NativeLocalListAccumulatorRevSource.hs']), multimod_compile_fail, ['NativeLocalListAccumulatorRuleFail', '-v0'])
test('NativeRevExplicitListO2RuleFail', extra_files(['../should_run/NativeRevExplicitListO2Ops.hs', '../should_run/NativeRevExplicitListO2Shunt.hs']), multimod_compile_fail, ['NativeRevExplicitListO2RuleFail', '-v0 -dsuppress-uniques -O2'])
test('NativeRevExplicitListO2WithheldFail', extra_files(['NativeRevExplicitListO2WithheldProvider.hs']), multimod_compile_fail, ['NativeRevExplicitListO2WithheldFail', '-v0 -O2'])
test('NativeRevExplicitListO2KindMismatchFail', extra_files(['../should_run/NativeRevExplicitListO2BoxMod.hs']), multimod_compile_fail, ['NativeRevExplicitListO2KindMismatchFail', '-v0'])
test('NativeOpenIndexedAppendSigFail', extra_files(['../should_run/PackedVecLibrary.hs']), multimod_compile_fail, ['NativeOpenIndexedAppendSigFail', '-v0 -fwrite-source-equations'])
test('NativeOpenIndexedAppendFail', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/OpenVectorAppend.hs']), multimod_compile_fail, ['NativeOpenIndexedAppendFail', '-v0 -fwrite-source-equations -dsuppress-uniques'])
test('NativeOpenIndexedAppendRulesFail', extra_files(['../should_run/PackedVecLibrary.hs']), multimod_compile_fail, ['NativeOpenIndexedAppendRulesFail', '-v0 -fwrite-source-equations'])
test('NativeOpenIndexedAppendStrictFail', extra_files(['NativeOpenIndexedAppendStrictProvider.hs']), multimod_compile_fail, ['NativeOpenIndexedAppendStrictFail', '-v0'])
test('NativeOpenZipRowsPatternFail', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/ZipLengthSource.hs']), multimod_compile_fail, ['NativeOpenZipRowsPatternFail', '-v0 -fwrite-source-equations -Werror=overlapping-patterns -Werror=incomplete-patterns'])
test('NativeOpenZipRowsNondecreasingFail', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/NativeOpenZipRowsVariants.hs']), multimod_compile_fail, ['NativeOpenZipRowsNondecreasingFail', '-v0 -fwrite-source-equations'])
test('NativeOpenZipRowsFail', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/ZipLengthSource.hs', '../should_run/NativeOpenZipRowsVariants.hs']), multimod_compile_fail, ['NativeOpenZipRowsFail', '-v0 -fwrite-source-equations'])
test('NativeOpenZipRowsRuleFail', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/ZipLengthSource.hs', '../should_run/NativeOpenZipRowsVariants.hs', 'NativeOpenZipRowsRuleSpoof.hs']), multimod_compile_fail, ['NativeOpenZipRowsRuleFail', '-v0 -O2 -fwrite-source-equations'])
test('NativeOpenPreludeZipWithFail', extra_files(['../should_run/PreludeMapLengthSize.hs', '../should_run/PreludeMapLengthSource.hs', '../should_run/PreludeMapLengthProof.hs', '../should_run/PreludeZipWithSource.hs', '../should_run/PreludeZipSource.hs', '../should_run/NativeOpenZipDemandControls.hs']), multimod_compile_fail, ['NativeOpenPreludeZipWithFail', '-v0 -fwrite-source-equations'])
test('NativeOpenPreludeZipWithRuleFail', extra_files(['../should_run/PreludeMapLengthSize.hs', 'NativeOpenPreludeZipWithBadFold.hs', 'NativeOpenPreludeZipWithBadFoldRules.hs']), multimod_compile_fail, ['NativeOpenPreludeZipWithRuleFail', '-v0 -O2 -fwrite-source-equations'])
test('NativeOpenPreludeZipWithInverseRuleFail', extra_files(['../should_run/PreludeMapLengthSize.hs', '../should_run/NativeOpenPreludeZipWithFoldProvider.hs', 'NativeOpenPreludeZipWithBadInverseRules.hs']), multimod_compile_fail, ['NativeOpenPreludeZipWithInverseRuleFail', '-v0 -O2 -fwrite-source-equations'])
test('NativeInferredSourceOperandsFail', extra_files(['../should_run/PackedVecLibrary.hs']), multimod_compile_fail, ['NativeInferredSourceOperandsFail', '-v0 -fwrite-source-equations'])
test('NativeOpenMinimumRuleFail', req_th, compile_fail, [''])
test('NativeStructuralCarriedArgsFail', extra_files(['../should_run/NativeStructuralCarriedArgsWorker.hs']), multimod_compile_fail, ['NativeStructuralCarriedArgsFail', '-v0'])
test('NativeIndependentConstructorRowsFail', extra_files(['../should_run/NativeIndependentConstructorRowsIndep.hs', '../should_run/NativeIndependentConstructorRowsGuarded.hs']), multimod_compile_fail, ['NativeIndependentConstructorRowsFail', '-v0'])
test('NativeStructuralSizePredicateFail', extra_files(['../should_run/NativeStructuralSizePredicateCount.hs']), multimod_compile_fail, ['NativeStructuralSizePredicateFail', '-v0'])
test('NativeOpenMonusFail', extra_files(['../should_run/PreludeMapLengthSize.hs', '../should_run/NativeOpenMonusSource.hs']), multimod_compile_fail, ['NativeOpenMonusFail', '-v0 -fwrite-source-equations'])
test('NativeRetainedFamilyGivenFail', extra_files(['../should_run/PackedVecLibrary.hs']), multimod_compile_fail, ['NativeRetainedFamilyGivenFail', '-v0'])
test('NativeOpenListFoldrCallbackFail', extra_files(['../should_run/NativeOpenListFoldrProducer.hs']), multimod_compile_fail, ['NativeOpenListFoldrCallbackFail', '-v0 -fwrite-source-equations'])
test('NativeOpenListFoldrFail', extra_files(['../should_run/PreludeMapLengthSize.hs', '../should_run/PreludeMapLengthSource.hs', '../should_run/PreludeMapLengthProof.hs', '../should_run/PreludeAppendLengthSource.hs', '../should_run/ListFoldrSource.hs']), multimod_compile_fail, ['NativeOpenListFoldrFail', '-v0'])
test('NativeOpenListFoldrStrictFail', extra_files(['../should_run/NativeOpenListFoldrProducer.hs', 'NativeOpenListFoldrAmbigMethods.hs']), multimod_compile_fail, ['NativeOpenListFoldrStrictFail', '-v0 -fwrite-source-equations -fomit-interface-pragmas -fno-write-if-simplified-core'])
test('NativeOpenListFoldrRuleFail', extra_files(['../should_run/PreludeMapLengthSize.hs', '../should_run/PreludeMapLengthSource.hs', '../should_run/PreludeMapLengthProof.hs', '../should_run/PreludeAppendLengthSource.hs', '../should_run/ListFoldrSource.hs', '../should_run/NativeOpenListFoldrProducer.hs']), multimod_compile_fail, ['NativeOpenListFoldrRuleFail', '-v0 -O1 -fwrite-source-equations'])
test('NativeOpenEitherFmapWrong', extra_files(['../should_run/PreludeFmapEitherProof.hs']), multimod_compile_fail, ['NativeOpenEitherFmapWrong', '-v0'])
test('NativeOpenEitherFmapSyntaxOff', normal, compile_fail, [''])
test('NativeOpenEitherFmapGiven', normal, compile_fail, ['-Wno-simplifiable-class-constraints'])
test('NativeOpenEitherFmapRule', extra_files(['../should_run/PreludeFmapEitherProof.hs', '../should_run/CheckedEitherInput.hs']), multimod_compile_fail, ['NativeOpenEitherFmapRule', '-v0 -O2 -fenable-rewrite-rules'])
test('NativeOpenEitherFmapOverlap', extra_files(['../should_run/NativeOpenEitherFmapProducer.hs']), multimod_compile_fail, ['NativeOpenEitherFmapOverlap', '-v0'])
test('NativeOpenEitherFmapStrict', normal, compile_fail, [''])
test('NativeOpenTheseFmapWrongInstance', extra_files(['../should_run/Row.hs', '../should_run/These.hs']), multimod_compile_fail, ['NativeOpenTheseFmapWrongInstance', '-v0'])
test('NativeOpenTheseFmapStrictLabel', normal, compile_fail, [''])
test('NativePolyNestedRuleOnHelper', normal, compile_fail, ['-O1'])
test('NativePolyNestedIncompleteBang', normal, compile_fail, ['-Wno-incomplete-patterns'])
test('NativePolyNestedStrictUnit', normal, compile_fail, [''])
test('NativeMultiParamNonApart', extra_files(['../should_run/NativeMultiParamMethodOpenEqProvider.hs']), multimod_compile_fail, ['NativeMultiParamNonApart', '-v0'])
test('NativeMultiParamMethodRule', extra_files(['../should_run/NativeMultiParamMethodOpenEqProvider.hs']), multimod_compile_fail, ['NativeMultiParamMethodRule', '-v0 -O1'])
test('NativeMultiParamBodyRejects', extra_files(['../should_run/NativeMultiParamMethodOpenEqProvider.hs']), multimod_compile_fail, ['NativeMultiParamBodyRejects', '-v0 -Wno-simplifiable-class-constraints'])
test('NativeOpenPairLinkableNoCode', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/NativeOpenPairLinkableAux.hs', '../should_run/NativeOpenPairLinkableWorker.hs'])], multimod_compile_fail, ['NativeOpenPairLinkableNoCode', '-v0 -fno-code -fwrite-interface -fenable-rewrite-rules'])
test('NativeRetainedNaturalRejects', extra_files(['../should_run/RetainedNaturals.hs', '../should_run/RetainedCharacters.hs']), multimod_compile_fail, ['NativeRetainedNaturalRejects', '-v0'])
test('NativeRetainedReboundRejects', extra_files(['../should_run/RetainedNaturals.hs', '../should_run/RetainedCharacters.hs']), multimod_compile_fail, ['NativeRetainedReboundRejects', '-v0'])
test('NativeOpenRetryInterfaceMismatch', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/RetryCharacters.hs', '../should_run/NativeOpenRetryInterfaceProducer.hs'])], multimod_compile_fail, ['NativeOpenRetryInterfaceMismatch', '-v0 -Wno-partial-type-signatures ' + config.ghc_th_way_flags])
test('NativeClosedLengthShort', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/ClosedLengthProducer.hs'])], multimod_compile_fail, ['NativeClosedLengthShort', '-v0 -Werror=unused-imports ' + config.ghc_th_way_flags])
test('NativeClosedComputedPairObserveRight', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/ComputedPair.hs', '../should_run/PairProjection.hs'])], multimod_compile_fail, ['NativeClosedComputedPairObserveRight', '-v0 -fomit-interface-pragmas -fno-write-if-simplified-core ' + config.ghc_th_way_flags])
test('NativeClosedComputedPairObserveLeft', [req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/ComputedPair.hs', '../should_run/PairProjection.hs'])], multimod_compile_fail, ['NativeClosedComputedPairObserveLeft', '-v0 -fomit-interface-pragmas -fno-write-if-simplified-core ' + config.ghc_th_way_flags])
test('NativeClosedBatchTermRejects', extra_files(['../should_run/ExistentialVec.hs', '../should_run/IndexedVec.hs', '../should_run/WitnessedBatch.hs', '../should_run/RectangularTable.hs']), multimod_compile_fail, ['NativeClosedBatchTermRejects', '-v0'])
test('NativeKnownPairRejects', extra_files(['../should_run/NativeKnownPairProvider.hs']), multimod_compile_fail, ['NativeKnownPairRejects', '-v0'])
test('NativeUnsaturatedInverse', normal, compile_fail, [''])
test('NativeUnsaturatedPatternRejects', normal, compile_fail, [''])
test('NativeUnsaturatedNoExtRejects', extra_files(['../should_run/NativeUnsaturatedProvider.hs', '../should_run/NativeStandaloneUnsaturationProvider.hs']), multimod_compile_fail, ['NativeUnsaturatedNoExtRejects', '-v0'])
test('NativeUnsaturatedBadInstanceHead', extra_files(['../should_run/NativeUnsaturatedProvider.hs']), multimod_compile_fail, ['NativeUnsaturatedBadInstanceHead', '-v0'])
test('NativeUnsaturatedMatchAndSynRejects', extra_files(['../should_run/NativeUnsaturatedProvider.hs', '../should_run/NativePartialSynonym.hs']), multimod_compile_fail, ['NativeUnsaturatedMatchAndSynRejects', '-v0'])
test('NativeStandaloneSomeOff', normal, compile_fail, ['-XHaskell2010'])
test('NativeStandaloneFlagsOff', normal, compile_fail, ['-XHaskell2010'])
test('NativeMatchableProjectionUnproved', normal, compile_fail, [''])
test('NativeLaterMatchOrdinaryRejects', extra_files(['../should_run/AnchorReceiver.hs', '../should_run/LaterMatchability.hs', '../should_run/PromotedEndo.hs']), multimod_compile_fail, ['NativeLaterMatchOrdinaryRejects', '-v0'])
test('NativeLaterMatchDependentRejects', extra_files(['../should_run/AnchorReceiver.hs', '../should_run/LaterMatchability.hs']), multimod_compile_fail, ['NativeLaterMatchDependentRejects', '-v0'])
test('NativeSynonymReifyRejects', [req_th, req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/NativeSynonymReifyProvider.hs', '../should_run/NativeSynonymReifyClient.hs'])], multimod_compile_fail, ['NativeSynonymReifyRejects', '-v0 ' + config.ghc_th_way_flags])
test('NativeIndexedClassReceiverMismatch', extra_files(['../should_run/IndexedMap.hs', '../should_run/NativeIndexedClassReceiverLate.hs']), multimod_compile_fail, ['NativeIndexedClassReceiverMismatch', '-v0'])
test('NativeIndexedClassReceiverUnderdetermined', extra_files(['../should_run/IndexedMap.hs']), multimod_compile_fail, ['NativeIndexedClassReceiverUnderdetermined', '-v0'])
test('NativeUnsaturatedInvisibleInverse', extra_files(['../should_run/InvisibleFamily.hs']), multimod_compile_fail, ['NativeUnsaturatedInvisibleInverse', '-v0'])
test('NativeUnsaturatedInvisibleMatchable', extra_files(['../should_run/InvisibleFamily.hs']), multimod_compile_fail, ['NativeUnsaturatedInvisibleMatchable', '-v0'])
test('NativeUnsaturatedInvisibleRequiredOff', extra_files(['../should_run/InvisibleFamily.hs']), multimod_compile_fail, ['NativeUnsaturatedInvisibleRequiredOff', '-v0'])
test('NativeTypeLambdaEtaTermination', normal, compile_fail, [''])
test('NativeTypeLambdaEtaMatchable', normal, compile_fail, [''])
test('NativeMillerInvalidPatterns', normal, compile_fail, [''])
test('NativeTypeLambdaEtaReject', extra_files(['../should_run/NativeTypeLambdaEtaLib.hs']), multimod_compile_fail, ['NativeTypeLambdaEtaReject', '-v0'])
test('NativeTypeLambdaQuoteWildcardRhs', req_th, compile_fail, [''])
test('NativeTypeLambdaQuoteScopeRejects', req_th, compile_fail, [''])
test('NativeTypeLambdaQuoteUnavailableKind', normal, compile_fail, [''])
test('NativeTypeLambdaQuoteWrongKind', [req_th, req_interp, req_rts_linker, only_ways(['normal'])], compile_fail, ['-dsuppress-uniques ' + config.ghc_th_way_flags])
test('NativeTypeLambdaQuoteStage', req_th, compile_fail, [''])
test('NativeTypeLambdaTypeAppScopeRejects', [req_th, req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/TypeLambda.hs', '../should_run/TypeLambdaArgument.hs'])], multimod_compile_fail, ['NativeTypeLambdaTypeAppScopeRejects', '-v0 ' + config.ghc_th_way_flags])
test('NativeTypeLambdaTypeAppWildcard', extra_files(['../should_run/TypeLambda.hs', '../should_run/TypeLambdaArgument.hs']), multimod_compile_fail, ['NativeTypeLambdaTypeAppWildcard', '-v0'])
test('NativeTypeLambdaTypeAppKind', [req_th, req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/TypeLambda.hs', '../should_run/TypeLambdaArgument.hs'])], multimod_compile_fail, ['NativeTypeLambdaTypeAppKind', '-v0 ' + config.ghc_th_way_flags])
test('NativeTypeLambdaTypeAppCaptureConflict', [req_th, req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/TypeLambda.hs', '../should_run/TypeLambdaArgument.hs'])], multimod_compile_fail, ['NativeTypeLambdaTypeAppCaptureConflict', '-v0 -dsuppress-uniques ' + config.ghc_th_way_flags])
test('NativeScopedSumMatchReject', extra_files(['../should_run/NativeScopedSumMatchLeft.hs', '../should_run/NativeScopedSumMatchRight.hs', '../should_run/NativeScopedSumMatchClient.hs']), multimod_compile_fail, ['NativeScopedSumMatchReject', '-v0'])
test('NativeGadtRetainedSumPayloadRejects', extra_files(['../should_run/NativeGadtRetainedSumProvider.hs']), multimod_compile_fail, ['NativeGadtRetainedSumPayloadRejects', '-v0'])
test('NativeGadtRetainedSumDeclRejects', extra_files(['../should_run/NativeGadtRetainedSumProvider.hs']), multimod_compile_fail, ['NativeGadtRetainedSumDeclRejects', '-v0'])
test('NativeGadtRetainedSumResultScope', extra_files(['../should_run/NativeGadtRetainedSumProvider.hs']), multimod_compile_fail, ['NativeGadtRetainedSumResultScope', '-v0'])
test('NativeGadtRetainedSumCoverage', extra_files(['../should_run/NativeGadtRetainedSumProvider.hs']), multimod_compile_fail, ['NativeGadtRetainedSumCoverage', '-v0 -Wincomplete-patterns -Woverlapping-patterns -Werror'])
test('NativeClosedFamilySumScopeRejects', extra_files(['../should_run/NativeClosedFamilySumProvider.hs']), multimod_compile_fail, ['NativeClosedFamilySumScopeRejects', '-v0'])
test('NativeClosedFamilySumCategoryReject', extra_files(['../should_run/NativeClosedFamilySumProvider.hs']), multimod_compile_fail, ['NativeClosedFamilySumCategoryReject', '-v0'])
test('NativeClosedFamilySumClientRejects', extra_files(['../should_run/NativeClosedFamilySumProvider.hs', '../should_run/NativeClosedFamilySumChain.hs']), multimod_compile_fail, ['NativeClosedFamilySumClientRejects', '-v0 -freduction-depth=8'])
test('NativeAssociatedSumDefaultScope', extra_files(['../should_run/NativeAssociatedSumProvider.hs', '../should_run/NativeAssociatedSumClass.hs']), multimod_compile_fail, ['NativeAssociatedSumDefaultScope', '-v0'])
test('NativeAssociatedSumFamilyRejects', extra_files(['../should_run/NativeAssociatedSumProvider.hs', '../should_run/NativeAssociatedSumClass.hs']), multimod_compile_fail, ['NativeAssociatedSumFamilyRejects', '-v0'])
test('NativeConstrainedSumEarlyDomain', extra_files(['../should_run/NativeAssociatedSumClass.hs', '../should_run/NativeAssociatedSumProvider.hs', '../should_run/NativeConstrainedSumProvider.hs']), multimod_compile_fail, ['NativeConstrainedSumEarlyDomain', '-v0'])
test('NativeConstrainedSumPatternRejects', extra_files(['../should_run/NativeAssociatedSumClass.hs', '../should_run/NativeAssociatedSumProvider.hs', '../should_run/NativeConstrainedSumProvider.hs']), multimod_compile_fail, ['NativeConstrainedSumPatternRejects', '-v0'])
test('NativeConstrainedSumMissingDomain', extra_files(['../should_run/NativeAssociatedSumClass.hs', '../should_run/NativeAssociatedSumProvider.hs', '../should_run/NativeConstrainedSumProvider.hs']), multimod_compile_fail, ['NativeConstrainedSumMissingDomain', '-v0 -fdefer-type-errors'])
test('NativeAssociatedPayloadOwnerRejects', extra_files(['../should_run/AssociatedPayloadSum.hs', '../should_run/ComposedPayloadSum.hs']), multimod_compile_fail, ['NativeAssociatedPayloadOwnerRejects', '-v0'])
test('NativeAssociatedPayloadSigRejects', extra_files(['../should_run/AssociatedPayloadSum.hs', '../should_run/ComposedPayloadSum.hs']), multimod_compile_fail, ['NativeAssociatedPayloadSigRejects', '-v0'])
test('NativeAssociatedPayloadClientRejects', extra_files(['../should_run/AssociatedPayloadSum.hs', '../should_run/ComposedPayloadSum.hs']), multimod_compile_fail, ['NativeAssociatedPayloadClientRejects', '-v0'])
test('NativeMonomorphicRetainedProjectionRejects', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/RetainedCharVector.hs', '../should_run/RetainedCharLength.hs']), multimod_compile_fail, ['NativeMonomorphicRetainedProjectionRejects', '-v0'])
test('NativeRetainedSiblingStrictSize', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/SiblingColumns.hs']), multimod_compile_fail, ['NativeRetainedSiblingStrictSize', '-v0'])
test('NativeRetainedSiblingFieldsRejects', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/SiblingColumns.hs', '../should_run/TypeLambda.hs']), multimod_compile_fail, ['NativeRetainedSiblingFieldsRejects', '-v0'])
test('NativeNamedSiblingRecordSyntaxFail', normal, compile_fail, [''])
test('NativeNamedSiblingRecordHeadFail', normal, compile_fail, [''])
test('NativeNamedSiblingForeignFieldFail', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/NamedSiblingColumns.hs']), multimod_compile_fail, ['NativeNamedSiblingForeignFieldFail', '-v0'])
test('NativeNamedSiblingMissingWerror', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/NamedSiblingColumns.hs']), multimod_compile_fail, ['NativeNamedSiblingMissingWerror', '-v0 -Werror=missing-fields'])
test('NativeNamedSiblingTcRejects', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/NamedSiblingColumns.hs', '../should_run/ParamColumns.hs']), multimod_compile_fail, ['NativeNamedSiblingTcRejects', '-v0 -O1 -fenable-rewrite-rules'])
test('NativeNamedRetainedRecordReifyFail', [req_th, req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/NamedSiblingColumns.hs'])], multimod_compile_fail, ['NativeNamedRetainedRecordReifyFail', '-v0 ' + config.ghc_th_way_flags])
test('NativeAlternatingBindersCallRejects', extra_files(['../should_run/NativeAlternatingBindersProvider.hs']), multimod_compile_fail, ['NativeAlternatingBindersCallRejects', '-v0'])
test('NativeAlternatingBindersMissingShow', extra_files(['../should_run/NativeAlternatingBindersProvider.hs']), multimod_compile_fail, ['NativeAlternatingBindersMissingShow', '-v0'])
test('NativeAlternatingBindersArrowRejects', normal, compile_fail, ['-v0'])
test('NativeAlternatingBindersRankRejects', extra_files(['../should_run/NativeAlternatingBindersProvider.hs', '../should_run/NativeAlternatingBindersDomain.hs']), multimod_compile_fail, ['NativeAlternatingBindersRankRejects', '-v0'])
test('NativeAlternatingBindersDeepIndependent', extra_files(['../should_run/NativeAlternatingBindersProvider.hs']), multimod_compile_fail, ['NativeAlternatingBindersDeepIndependent', '-v0'])
test('NativeLiftedCallbackWrongDomain', extra_files(['../should_run/RuntimeOrdering.hs', '../should_run/CompareAt.hs']), multimod_compile_fail, ['NativeLiftedCallbackWrongDomain', '-v0'])
test('NativeLiftedCallbackSwapped', extra_files(['../should_run/RuntimeOrdering.hs', '../should_run/CompareAt.hs']), multimod_compile_fail, ['NativeLiftedCallbackSwapped', '-v0'])
test('NativeLiftedCallbackFamilyBad', extra_files(['../should_run/RuntimeOrdering.hs', '../should_run/CompareAt.hs']), multimod_compile_fail, ['NativeLiftedCallbackFamilyBad', '-v0'])
test('NativeLiftedCallbackNoInverse', normal, compile_fail, [''])
test('NativeLiftedCallbackWrongTuple', extra_files(['../should_run/NativeLiftedCallbackProvider.hs']), multimod_compile_fail, ['NativeLiftedCallbackWrongTuple', '-v0'])
test('NativeLiftedCallbackWrongEndpoint', extra_files(['../should_run/NativeLiftedCallbackProvider.hs']), multimod_compile_fail, ['NativeLiftedCallbackWrongEndpoint', '-v0'])
test('NativeLiftedCallbackRigidInput', normal, compile_fail, [''])
test('NativeNamedCallbackWrong', extra_files(['../should_run/PreludeMapLengthSize.hs', '../should_run/PreludeZipMapRuntime.hs', '../should_run/PreludeZipRuntime.hs', '../should_run/NativeNamedCallbackOtherSizes.hs', '../should_run/NativeNamedCallbackMeasuredZip.hs']), multimod_compile_fail, ['NativeNamedCallbackWrong', '-v0'])
test('NativeNamedCallbackChangeSize', extra_files(['../should_run/PreludeMapLengthSize.hs', '../should_run/PreludeZipMapRuntime.hs', '../should_run/PreludeZipRuntime.hs', '../should_run/NativeNamedCallbackMeasuredZip.hs', 'NativeNamedCallbackChangeSizeRule.hs']), multimod_compile_fail, ['NativeNamedCallbackChangeSize', '-v0 -O1 -fenable-rewrite-rules'])
test('NativeOpaqueCallbackAliasReject', extra_files(['../should_run/NativeOpaqueCallbackAliasProof.hs', '../should_run/NativeOpaqueCallbackAliasProvider.hs']), multimod_compile_fail, ['NativeOpaqueCallbackAliasReject', '-v0'])
test('NativeNamedOpaqueCallbackReject', extra_files(['../should_run/NativeNamedOpaqueCallbackProvider.hs', '../should_run/NativeNamedOpaqueCallbackAlias.hs', '../should_run/NativeNamedOpaqueCallbackPublic.hs', 'NativeNamedOpaqueCallbackLexical.hs']), multimod_compile_fail, ['NativeNamedOpaqueCallbackReject', '-v0'])
test('NativeNamedOpaqueCharacterReject', extra_files(['../should_run/CharacterDecision.hs']), multimod_compile_fail, ['NativeNamedOpaqueCharacterReject', '-v0'])
test('NativeRetainedMatchabilityTooLate', normal, compile_fail, [''])
test('NativeRetainedMatchabilityBad', normal, compile_fail, [''])
test('NativeNestedPackagePatEscape', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/NativeGadtRetainedSumProvider.hs', '../should_run/NativeNestedPackagePatProvider.hs']), multimod_compile_fail, ['NativeNestedPackagePatEscape', '-v0'])
test('NativeNestedPackagePatPartial', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/NativeGadtRetainedSumProvider.hs', '../should_run/NativeNestedPackagePatProvider.hs']), multimod_compile_fail, ['NativeNestedPackagePatPartial', '-v0 -Werror=incomplete-patterns -Werror=inaccessible-code -Werror=overlapping-patterns'])
test('NativeTypeLetQuoteDisabled', [req_th, req_interp, req_rts_linker, only_ways(['normal'])], compile_fail, [config.ghc_th_way_flags])
test('NativeTypeLetQuoteBadRhs', [normalise_errmsg_fun(normalise_type_let_binders), req_th, req_interp, req_rts_linker, only_ways(['normal'])], compile_fail, [config.ghc_th_way_flags])
test('NativeTypeLetDisabled', normal, compile_fail, [''])
test('NativeTypeLetSignedName', normal, compile_fail, [''])
test('NativeTypeLetScope', normal, compile_fail, [''])
test('NativeTypeLetDupPat', normal, compile_fail, [''])
test('NativeTypeLetPatterns', extra_files(['../should_run/NativeTypeLetPairBindings.hs']), multimod_compile_fail, ['NativeTypeLetPatterns', '-v0'])
test('NativeTypeLetBadKinds', normal, compile_fail, [''])
test('NativeTypeLetRigid', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/TypeLet.hs', '../should_run/NativeTypeLetSigned.hs', '../should_run/NativeTypeLetPairBindings.hs']), multimod_compile_fail, ['NativeTypeLetRigid', '-v0'])
test('NativeClosedMatchabilityReject', extra_files(['../should_run/NativeClosedMatchabilityProvider.hs']), multimod_compile_fail, ['NativeClosedMatchabilityReject', '-v0'])
test('NativeClosedMatchabilityInverse', normal, compile_fail, [''])
test('NativeOpenMatchabilityConflict', extra_files(['../should_compile/T14038.hs']), multimod_compile_fail, ['NativeOpenMatchabilityConflict', '-v0'])
test('NativeOpenMatchabilityDistinctIndices', normal, compile_fail, [''])
test('NativeOpenMatchabilityParent', extra_files(['NativeOpenMatchabilityFixed.hs']), multimod_compile_fail, ['NativeOpenMatchabilityParent', '-v0'])
test('NativeOpenMatchabilityWrongCong', extra_files(['../should_run/NativeOpenMatchabilityCongNat.hs']), multimod_compile_fail, ['NativeOpenMatchabilityWrongCong', '-v0 -dsuppress-uniques'])
test('NativePercentArrowDuplicate', normal, compile_fail, [''])
test('NativePercentArrowWrong', normal, compile_fail, [''])
test('NativePercentArrowNoModifiers', normal, compile_fail, ['-Werror=unrecognised-modifiers'])
test('NativePercentArrowRecord', normal, compile_fail, ['-Werror=unrecognised-modifiers'])
test('NativePercentArrowAliases', extra_files(['NativePercentArrowAliasProvider.hs']), multimod_compile_fail, ['NativePercentArrowAliases', '-v0'])
test('NativePercentArrowPprMismatch', normal, compile_fail, ['-XLinearTypes -XModifiers'])
test('NativePercentArrowPprLost', normal, compile_fail, [''])
test('NativePercentArrowPprTelescope', extra_files(['../should_fail/BadTelescope.hs']), multimod_compile_fail, ['NativePercentArrowPprTelescope', '-v0 -fprint-explicit-matchabilities'])
test('NativeTypeCaseRigid', extra_files(['../should_run/OpenMapWorker.hs', '../should_run/NativeCase.hs', '../should_run/NativeNestedCase.hs']), multimod_compile_fail, ['NativeTypeCaseRigid', '-v0'])
test('NativeTypeCaseFallbackRigid', extra_files(['../should_run/NativeTypeCaseFallback.hs']), multimod_compile_fail, ['NativeTypeCaseFallbackRigid', '-v0'])
test('NativeTypeCaseLetWrong', extra_files(['../should_run/OpenMapWorker.hs', '../should_run/NativeCase.hs']), multimod_compile_fail, ['NativeTypeCaseLetWrong', '-v0'])
test('NativeTypeCaseSynonymCatchAll', extra_files(['../should_run/NativeTypeCaseHeadProvider.hs']), multimod_compile_fail, ['NativeTypeCaseSynonymCatchAll', '-v0'])
test('NativeTypeCaseInvalid', normal, compile_fail, [''])
test('NativeTypeCaseEscape', normal, compile_fail, [''])
test('NativeTypeCaseBadPattern', normal, compile_fail, [''])
test('NativeTypeCaseTupleKindEscape', normal, compile_fail, [''])
test('NativeTypeCaseTupleKindRhsEscape', normal, compile_fail, [''])
test('NativeTypeCaseForwardKind', normal, compile_fail, [''])
test('NativeTypeCaseAliasKindDiagnostic', normal, compile_fail, [''])
test('NativeTypeCaseDisabled', normal, compile_fail, [''])
test('NativeTypeCaseBranchKind', normal, compile_fail, [''])
test('NativeTypeCaseForallResult', normal, compile_fail, [''])
test('NativeTypeCaseSignatureDistinct', normal, compile_fail, [''])
test('NativeTypeCaseScrutinee', normal, compile_fail, [''])
test('NativeTypeCaseLetMonomorphic', normal, compile_fail, [''])
test('NativeTypeCaseLetUnowned', normal, compile_fail, [''])
test('NativeTypeCaseFamilyHead', normal, compile_fail, [''])
test('NativeTypeCaseDominatedRhs', normal, compile_fail, [''])
test('NativeTypeCaseDominatedWrongKind', normal, compile_fail, [''])
test('NativeTypeCaseNestedAliasHead', normal, compile_fail, [''])
test('NativeTypeCaseOpaqueIndex', normal, compile_fail, [''])
test('NativeTypeCaseErasedAlias', normal, compile_fail, [''])
test('NativeTypeCaseErasedWildcard', normal, compile_fail, [''])
test('NativeTypeCaseHiddenAlias', normal, compile_fail, [''])
test('NativeTypeCaseHiddenErased', normal, compile_fail, [''])
test('NativeTypeCaseFamilyRigid', extra_files(['../should_run/FamilyCasePayload.hs']), multimod_compile_fail, ['NativeTypeCaseFamilyRigid', '-v0'])
test('NativeTypeCaseFamilyRecursion', extra_files(['../should_run/FamilyCasePayload.hs']), multimod_compile_fail, ['NativeTypeCaseFamilyRecursion', '-v0'])
test('NativeTypeCaseFieldReject', extra_files(['../should_run/NativeNestedCase.hs', '../should_run/NativeTypeCaseFieldCompoundKind.hs', '../should_run/NativeTypeCaseRetainedField.hs']), multimod_compile_fail, ['NativeTypeCaseFieldReject', '-v0'])
test('NativeTypeCaseFieldEscape', normal, compile_fail, [''])
test('NativeTypeCaseFieldFamilyKind', normal, compile_fail, [''])
test('NativeTypeCaseChangeHead', normal, compile_fail, ['-O2'])
test('NativeTypeCaseRecursiveIndex', normal, compile_fail, ['-freduction-depth=8'])
test('NativeTypeCaseScopedResultReject', extra_files(['../should_run/NativeTypeCaseScopedResultDomain.hs', '../should_run/NativeTypeCaseScopedResultProvide.hs', '../should_run/NativeTypeCaseScopedResultConsume.hs']), multimod_compile_fail, ['NativeTypeCaseScopedResultReject', '-v0'])
test('NativeTypeCaseOrderedScopeReject', extra_files(['../should_run/NativeTypeCaseOrderedScopeDomain.hs', '../should_run/NativeTypeCaseOrderedScopeProvide.hs', '../should_run/NativeTypeCaseOrderedScopeConsume.hs']), multimod_compile_fail, ['NativeTypeCaseOrderedScopeReject', '-v0'])
test('NativeTypeCaseRetainedThWrongClients', [req_th, req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/NativeTypeCaseRetainedThRaw.hs', '../should_run/NativeTypeCaseRetainedThChooseAcross.hs', '../should_run/NativeTypeCaseRetainedThRenderAcross.hs'])], multimod_compile_fail, ['NativeTypeCaseRetainedThWrongClients', '-v0 ' + config.ghc_th_way_flags])
test('NativeTypeCaseRetainedThEscape', [req_th, req_interp, req_rts_linker, only_ways(['normal'])], compile_fail, [config.ghc_th_way_flags])
test('NativeTypeCaseRetainedThCaptureNested', [req_th, req_interp, req_rts_linker, only_ways(['normal'])], compile_fail, [config.ghc_th_way_flags])
test('NativeTypeCaseRetainedThWrongVar', [normalise_errmsg_fun(normalise_malformed_th_name), req_th, req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/NativeRetainedTH.hs'])], multimod_compile_fail, ['NativeTypeCaseRetainedThWrongVar', '-v0 ' + config.ghc_th_way_flags])
test('NativeTypeCaseRetainedThIndexScope', [normalise_errmsg_fun(normalise_malformed_th_name), req_th, req_interp, req_rts_linker, only_ways(['normal'])], compile_fail, [config.ghc_th_way_flags])
test('NativeTypeCaseRetainedThStageIdx', [req_th, req_interp, req_rts_linker, only_ways(['normal'])], compile_fail, [config.ghc_th_way_flags])
test('NativeTypeCaseRetainedThSeparateWrong', [req_th, req_interp, req_rts_linker, only_ways(['normal'])], compile_fail, [config.ghc_th_way_flags])
test('NativeTypeCaseRetainedConThBadScope', [normalise_errmsg_fun(normalise_malformed_th_name), req_th, req_interp, req_rts_linker, only_ways(['normal']), extra_files(['../should_run/NativeTypeCaseRetainedConThProvider.hs'])], multimod_compile_fail, ['NativeTypeCaseRetainedConThBadScope', '-v0 ' + config.ghc_th_way_flags])
test('NativeRetainedConstructorContextWrong', extra_files(['../should_run/retained-constructor-context/Provider.hs']), multimod_compile_fail, ['NativeRetainedConstructorContextWrong', '-v0'])
test('NativeNestedRetainedCaseReject', extra_files(['../should_run/nested-retained-case/Provider.hs']), multimod_compile_fail, ['NativeNestedRetainedCaseReject', '-v0 -dsuppress-uniques'])
test('NativeRetainedFunctionRulesCallbackWrong', extra_files(['../should_run/CallbackRules.hs']), multimod_compile_fail, ['NativeRetainedFunctionRulesCallbackWrong', '-v0'])
test('NativeRetainedFunctionRulesLaterBinder', normal, compile_fail, ['-O2'])
test('NativeRetainedFunctionRulesBadScope', normal, compile_fail, ['-O2'])
test('NativeRetainedFunctionRulesTermInReq', extra_files(['../should_run/VisibleRuleArguments.hs']), multimod_compile_fail, ['NativeRetainedFunctionRulesTermInReq', '-v0'])
test('NativeRetainedFunctionRulesWrongRequired', extra_files(['../should_run/VisibleRuleArguments.hs']), multimod_compile_fail, ['NativeRetainedFunctionRulesWrongRequired', '-v0'])
test('NativeSimplifierEscape', extra_files(['../should_run/implicit-existential-source/WitnessSchema.hs']), multimod_compile_fail, ['NativeSimplifierEscape', '-v0 -dsuppress-uniques'])
test('NativeFunctionIndexWrongIso', extra_files(['../should_run/BookIsomorphism.hs', '../should_run/NativeFunctionIndexIsoIdentity.hs']), multimod_compile_fail, ['NativeFunctionIndexWrongIso', '-v0 -fno-enable-rewrite-rules'])
test('NativeFunctionIndexStrictIso', extra_files(['../should_run/NativeFunctionIndexIsoIdentity.hs']), multimod_compile_fail, ['NativeFunctionIndexStrictIso', '-v0 -fno-enable-rewrite-rules'])
test('NativeFunctionIndexChangedRule', extra_files(['../should_run/NativeFunctionIndexIsoIdentity.hs']), multimod_compile_fail, ['NativeFunctionIndexChangedRule', '-v0 -O1 -fenable-rewrite-rules -Wno-inline-rule-shadowing -Wno-orphans'])
test('QuantifiedGadtIndexWrong', extra_files(['../should_run/QuantifiedGadtIndex.hs']), multimod_compile_fail, ['QuantifiedGadtIndexWrong', '-v0'])
test('NativeRetainedPackageFamBad', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/RetainedNat.hs']), multimod_compile_fail, ['NativeRetainedPackageFamBad', '-v0'])
test('NativeRetainedPackageDepBad', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/RetainedNat.hs', '../should_run/PackedLength.hs', '../should_run/PackedProjection.hs', '../should_run/NativeRetainedPackageProviders.hs']), multimod_compile_fail, ['NativeRetainedPackageDepBad', '-v0 -Wno-inaccessible-code -Wno-overlapping-patterns'])
test('NativeRetainedPackageImpossible', extra_files(['../should_run/PackedVecLibrary.hs']), multimod_compile_fail, ['NativeRetainedPackageImpossible', '-v0 -Werror=inaccessible-code'])
test('NativeRetainedPackageAmbiguous', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/DependentPair.hs', '../should_run/ConservedPartition.hs']), multimod_compile_fail, ['NativeRetainedPackageAmbiguous', '-v0'])
test('NativeRetainedPackageClientBad', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/DependentPair.hs', '../should_run/RetainedNat.hs', '../should_run/ConservedPartition.hs', '../should_run/StoredVector.hs']), multimod_compile_fail, ['NativeRetainedPackageClientBad', '-v0'])
test('NativeRetainedPackageStrictFirst', extra_files(['NativeRetainedPackageStrictPair.hs']), multimod_compile_fail, ['NativeRetainedPackageStrictFirst', '-v0'])
test('NativeRetainedPackageShiftedWorker', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/RetainedNat.hs', 'NativeRetainedPackageShiftedWitness.hs']), multimod_compile_fail, ['NativeRetainedPackageShiftedWorker', '-v0 -fwrite-source-equations'])
test('NativeRetainedPackageWorkersBad', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/PackedLength.hs', 'NativeRetainedPackageProjRule.hs']), multimod_compile_fail, ['NativeRetainedPackageWorkersBad', '-v0 -O1 -fenable-rewrite-rules -Wno-orphans -Wno-inline-rule-shadowing'])
test('NativeCertifiedSplitReject', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/CertifiedSplit.hs']), multimod_compile_fail, ['NativeCertifiedSplitReject', '-v0 -fwrite-source-equations'])
test('NativeAppUnderRetainedEqualityReject', extra_files(['../should_run/app-under-retained-equality/Provider.hs']), multimod_compile_fail, ['NativeAppUnderRetainedEqualityReject', '-v0'])
test('NativeRetainedLinearBangEarly', extra_files(['../should_run/NativeRetainedLinearBangProvider.hs']),
     multimod_compile_fail, ['NativeRetainedLinearBangEarly', '-v0'])
test('NativeRetainedLinearBangAlias', extra_files(['../should_run/NativeRetainedLinearBangProvider.hs']),
     multimod_compile_fail, ['NativeRetainedLinearBangAlias', '-v0'])
test('NativeLinearRetainedPackageReject', extra_files(['../should_run/NativeLinearRetainedPackageProvider.hs']), multimod_compile_fail, ['NativeLinearRetainedPackageReject', '-v0 -Werror=incomplete-patterns'])
test('NativeLinearRetainedPackageFallthroughReject', extra_files(['../should_run/NativeLinearRetainedPackageProvider.hs']), multimod_compile_fail, ['NativeLinearRetainedPackageFallthroughReject', '-v0 -Werror=incomplete-patterns'])
test('NativeLinearRetainedPackageEvidenceReject', extra_files(['../should_run/NativeLinearRetainedPackageProvider.hs']), multimod_compile_fail, ['NativeLinearRetainedPackageEvidenceReject', '-v0 -Werror=incomplete-patterns'])
test('NativeNamedSplitScope', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/NativeNamedSplitOpaque.hs']), multimod_compile_fail, ['NativeNamedSplitScope', '-v0'])
test('NativeNamedSplitIncompletePlan', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/NativeNamedSplitOpaque.hs']), multimod_compile_fail, ['NativeNamedSplitIncompletePlan', '-v0'])
test('NativeIndexedClauseCoverage', normal, compile_fail,
     ['-Werror=incomplete-patterns -Werror=overlapping-patterns -Werror=inaccessible-code'])
test('NativeIndexedFinMissingAndMatrix', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/ParameterizedIndexLibrary.hs', '../should_run/NativeIndexedFinGate.hs']), multimod_compile_fail, ['NativeIndexedFinMissingAndMatrix', '-v0 -fwrite-source-equations -Werror=incomplete-patterns'])
test('NativeIndexedFinMissing', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/ParameterizedIndexLibrary.hs', '../should_run/NativeIndexedFinGate.hs']), multimod_compile_fail, ['NativeIndexedFinMissing', '-v0 -fwrite-source-equations -Werror=incomplete-patterns'])
test('NativeIndexedFinMissingSucc', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/ParameterizedIndexLibrary.hs']), multimod_compile_fail, ['NativeIndexedFinMissingSucc', '-v0 -fwrite-source-equations -Werror=incomplete-patterns'])
test('NativeIndexedFinConstructorsBad', extra_files(['../should_run/PackedVecLibrary.hs']), multimod_compile_fail, ['NativeIndexedFinConstructorsBad', '-v0 -fwrite-source-equations'])
test('NativeIndexedFinBadCellField', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/ParameterizedIndexLibrary.hs', '../should_run/AlignedList.hs', '../should_run/NativeIndexedFinExtra.hs']), multimod_compile_fail, ['NativeIndexedFinBadCellField', '-v0 -fwrite-source-equations'])
test('NativeIndexedFinWrongElemTy', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/AlignedList.hs']), multimod_compile_fail, ['NativeIndexedFinWrongElemTy', '-v0 -fwrite-source-equations'])
test('NativeIndexedFinClientsBad', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/ParameterizedIndexLibrary.hs', '../should_run/AlignedList.hs', '../should_run/NativeIndexedFinExtra.hs']), multimod_compile_fail, ['NativeIndexedFinClientsBad', '-v0 -fwrite-source-equations'])
test('NativeIndexedConsProofBad', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/NativeIndexedConsProof.hs']), multimod_compile_fail, ['NativeIndexedConsProofBad', '-v0 -O1'])
test('NativeRetainedCastNominal', extra_files(['../should_run/PackedVecLibrary.hs']), multimod_compile_fail, ['NativeRetainedCastNominal', '-v0'])
test('NativeRetainedCastLength', extra_files(['../should_run/PackedVecLibrary.hs']), multimod_compile_fail, ['NativeRetainedCastLength', '-v0'])
test('NativeRetainedCastDomainReject', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/ParameterizedIndexLibrary.hs']), multimod_compile_fail, ['NativeRetainedCastDomainReject', '-v0'])
test('NativeRetainedCastDomainBranchWrong', extra_files(['../should_run/PackedVecLibrary.hs']), multimod_compile_fail, ['NativeRetainedCastDomainBranchWrong', '-v0 -dsuppress-uniques'])
test('NativeDefaultVectorBadHead', extra_files(['../should_run/DefaultVector.hs', '../should_run/PackedVecLibrary.hs']), multimod_compile_fail, ['NativeDefaultVectorBadHead', '-v0'])
test('NativeMixedPackageInterfaceIncompatible', normal, compile_fail, [''])
test('NativeExistentialInstancesReject', extra_files(['../should_run/ErasedStream.hs', '../should_run/StreamPreview.hs']), multimod_compile_fail, ['NativeExistentialInstancesReject', '-v0'])
test('NativeExistentialInstancesInstancesBad', extra_files(['../should_run/ErasedStream.hs']), multimod_compile_fail, ['NativeExistentialInstancesInstancesBad', '-v0'])
test('NativeExistentialSourceEscape', extra_files(['../should_run/erased-existential-source/Provider.hs']), multimod_compile_fail, ['NativeExistentialSourceEscape', '-v0'])
test('NativeExistentialSourceScope', extra_files(['../should_run/erased-existential-source/Provider.hs']), multimod_compile_fail, ['NativeExistentialSourceScope', '-v0'])
test('NativeExistentialSourceWrongWitnessKind', extra_files(['../should_run/erased-existential-source/Provider.hs']), multimod_compile_fail, ['NativeExistentialSourceWrongWitnessKind', '-v0'])
test('NativeExistentialSourceWitnessTerm', extra_files(['../should_run/erased-existential-source/Provider.hs']), multimod_compile_fail, ['NativeExistentialSourceWitnessTerm', '-v0'])
test('NativeExistentialSourceWrongPayload', extra_files(['../should_run/erased-existential-source/Provider.hs']), multimod_compile_fail, ['NativeExistentialSourceWrongPayload', '-v0'])
test('NativeExistentialSourceMissingSchema', normal, compile_fail, [''])
test('NativeExistentialSourceWrongSchema', normal, compile_fail, [''])
test('NativeExistentialSourceWithoutExtension', normal, compile_fail, [''])
test('NativeExistentialSourceRecordMarker', normal, compile_fail, [''])
test('NativeExistentialSourceOverSat', extra_files(['../should_run/erased-existential-source/Provider.hs']), multimod_compile_fail, ['NativeExistentialSourceOverSat', '-v0'])
test('NativeConstrainedFamilyRulesBad', extra_files(['../should_run/PackedVecLibrary.hs', '../should_run/ParameterizedIndexLibrary.hs', '../should_run/FinitePosition.hs', '../should_run/NativeConstrainedFamilyRulesProvider.hs']), multimod_compile_fail, ['NativeConstrainedFamilyRulesBad', '-v0 -fwrite-source-equations -fdefer-type-errors'])
test('NativeDataFamilyPromoDisabled', extra_files(['../should_run/data-family-promotion/TupleProvider.hs']), multimod_compile_fail, ['NativeDataFamilyPromoDisabled', '-v0'])
test('NativeDataFamilyPromoWrongKind', extra_files(['../should_run/data-family-promotion/TupleProvider.hs']), multimod_compile_fail, ['NativeDataFamilyPromoWrongKind', '-v0'])
test('NativeDataFamilyPromoWrongRefinement', extra_files(['../should_run/data-family-promotion/TupleProvider.hs']), multimod_compile_fail, ['NativeDataFamilyPromoWrongRefinement', '-v0'])
test('NativeDataFamilyPromoWrongProof', extra_files(['../should_run/data-family-promotion/TupleProvider.hs']), multimod_compile_fail, ['NativeDataFamilyPromoWrongProof', '-v0'])
test('NativeDataFamilyPromoWrongCoercion', extra_files(['../should_run/data-family-promotion/TupleProvider.hs']), multimod_compile_fail, ['NativeDataFamilyPromoWrongCoercion', '-v0'])
test('NativeDataFamilyPromoUnsupportedCons', extra_files(['../should_run/data-family-promotion/TupleProvider.hs']), multimod_compile_fail, ['NativeDataFamilyPromoUnsupportedCons', '-v0'])
test('NativeDataFamilyRetainedWrongIdentity', extra_files(['../should_run/data-family-promotion/TupleProvider.hs']), multimod_compile_fail, ['NativeDataFamilyRetainedWrongIdentity', '-v0'])
test('NativeDataFamilyRetainedStuckFamily', normal, compile, [''])
test('NativeDataFamilyOperandWrongIndex', extra_files(['../should_run/data-family-promotion/TupleProvider.hs', '../should_run/data-family-promotion/RetainedTuple.hs']), multimod_compile_fail, ['NativeDataFamilyOperandWrongIndex', '-v0'])
test('NativeDataFamilyOperandStrictField', extra_files(['../should_run/data-family-promotion/TupleProvider.hs']), multimod_compile_fail, ['NativeDataFamilyOperandStrictField', '-v0'])
test('NativeDataFamilyOperandWrongRefinement', extra_files(['../should_run/data-family-promotion/TupleProvider.hs']), multimod_compile_fail, ['NativeDataFamilyOperandWrongRefinement', '-v0'])
test('NativePromotedClassMappingWrongTag', extra_files(['../should_run/MappingWorker.hs', '../should_run/promoted-class/MappingTags.hs']), multimod_compile_fail, ['NativePromotedClassMappingWrongTag', '-v0'])
test('NativePromotedClassMappingGiven', extra_files(['../should_run/MappingWorker.hs']), multimod_compile_fail, ['NativePromotedClassMappingGiven', '-v0'])
test('NativePromotedClassDirectGiven', normal, compile_fail, [''])
test('NativePromotedClassDirectOtherHead', normal, compile_fail, [''])
test('NativePromotedClassDirectCancel', normal, compile_fail, [''])
test('NativePromotedClassDirectChangedRule', normal, compile_fail, ['-fenable-rewrite-rules'])
test('NativePromotedClassDirectStrictField', extra_files(['../should_run/promoted-class/DirectMappingProvider.hs']), multimod_compile_fail, ['NativePromotedClassDirectStrictField', '-v0'])
test('NativePromotedClassDirectOpaqueWorker', extra_files(['NativePromotedClassDirectOpaqueWorker_Prov.hs']), multimod_compile_fail, ['NativePromotedClassDirectOpaqueWorker', '-v0 -O2 -fignore-interface-pragmas'])
test('NativePromotedClassMissingGiven', normal, compile_fail, [''])
test('NativeStoredDictCompeting', extra_files(['../should_run/promoted-class/stored-dictionary/StoredEvidence.hs', '../should_run/promoted-class/stored-dictionary/Selector.hs']), multimod_compile_fail, ['NativeStoredDictCompeting', '-v0'])
test('NativeStoredDictCompetingDirect', extra_files(['../should_run/promoted-class/stored-dictionary/StoredEvidence.hs', '../should_run/promoted-class/stored-dictionary/Selector.hs']), multimod_compile_fail, ['NativeStoredDictCompetingDirect', '-v0'])
test('NativeStoredDictLinearField', extra_files(['../should_run/promoted-class/stored-dictionary/StoredEvidence.hs', '../should_run/promoted-class/stored-dictionary/Selector.hs']), multimod_compile_fail, ['NativeStoredDictLinearField', '-v0'])
test('NativeStoredDictLinearCase', extra_files(['../should_run/promoted-class/stored-dictionary/StoredEvidence.hs', '../should_run/promoted-class/stored-dictionary/Selector.hs']), multimod_compile_fail, ['NativeStoredDictLinearCase', '-v0'])
test('NativeScopedDictMissingClass', extra_files(['../should_run/NativeScopedDictExportProvider.hs']), multimod_compile_fail, ['NativeScopedDictMissingClass', '-v0'])
test('NativeScopedDictWrongOperand', extra_files(['../should_run/NativeScopedDictExportProvider.hs']), multimod_compile_fail, ['NativeScopedDictWrongOperand', '-v0'])
test('NativeScopedDictCombinedMissing', extra_files(['../should_run/NativeScopedDictExportProvider.hs']), multimod_compile_fail, ['NativeScopedDictCombinedMissing', '-v0'])
test('NativeScopedFamilyWrongLength', extra_files(['../should_run/promoted-class/ScopedFamilyMethodProvider.hs']), multimod_compile_fail, ['NativeScopedFamilyWrongLength', '-v0'])
test('NativeScopedFamilyNonVarReceiver', extra_files(['../should_run/promoted-class/ScopedFamilyMethodProvider.hs']), multimod_compile_fail, ['NativeScopedFamilyNonVarReceiver', '-v0'])
test('NativeScopedFamilyAmbiguous', extra_files(['../should_run/promoted-class/ScopedFamilyMethodProvider.hs']), multimod_compile_fail, ['NativeScopedFamilyAmbiguous', '-v0'])
test('NativeScopedFamilyMissingOwner', extra_files(['../should_run/promoted-class/ScopedFamilyMethodProvider.hs']), multimod_compile_fail, ['NativeScopedFamilyMissingOwner', '-v0'])
test('NativeScopedFamilyWrongOwner', extra_files(['../should_run/promoted-class/ScopedFamilyMethodProvider.hs']), multimod_compile_fail, ['NativeScopedFamilyWrongOwner', '-v0'])
test('NativeScopedFamilyCrossedIndex', extra_files(['../should_run/promoted-class/ScopedFamilyMethodProvider.hs']), multimod_compile_fail, ['NativeScopedFamilyCrossedIndex', '-v0'])
test('NativeRetainedFamDomAliasOpen', extra_files(['../should_run/ConstrainedElements.hs']), multimod_compile_fail, ['NativeRetainedFamDomAliasOpen', '-v0'])
test('NativeRetainedFamDomAliasEscape', extra_files(['../should_run/ConstrainedElements.hs']), multimod_compile_fail, ['NativeRetainedFamDomAliasEscape', '-v0'])
test('NativeRetainedFamDomForgotten', extra_files(['../should_run/ConstrainedElements.hs']), multimod_compile_fail, ['NativeRetainedFamDomForgotten', '-v0'])
test('NativeRetainedFamDomMissingPrefix', extra_files(['../should_run/ConstrainedElements.hs']), multimod_compile_fail, ['NativeRetainedFamDomMissingPrefix', '-v0'])
test('NativeRetainedFamDomMissingKind', extra_files(['../should_run/ConstrainedElements.hs']), multimod_compile_fail, ['NativeRetainedFamDomMissingKind', '-v0'])
test('NativeRetainedFamDomWrongTag', extra_files(['../should_run/ConstrainedElements.hs']), multimod_compile_fail, ['NativeRetainedFamDomWrongTag', '-v0'])
test('NativeRetainedFamDomLateGiven', extra_files(['../should_run/ConstrainedElements.hs']), multimod_compile_fail, ['NativeRetainedFamDomLateGiven', '-v0'])
test('NativeRetainedFamDomCallbackEscape', extra_files(['../should_run/ConstrainedElements.hs']), multimod_compile_fail, ['NativeRetainedFamDomCallbackEscape', '-v0'])
test('NativeRetainedFamDomCallbackMissing', extra_files(['../should_run/ConstrainedElements.hs']), multimod_compile_fail, ['NativeRetainedFamDomCallbackMissing', '-v0'])
test('NativeRetainedFamDomMissingForeach', extra_files(['../should_run/ConstrainedElements.hs']), multimod_compile_fail, ['NativeRetainedFamDomMissingForeach', '-v0'])
test('NativeRetainedFamDomMissingViews', extra_files(['../should_run/ConstrainedElements.hs', '../should_run/ConstrainedElementsClient.hs']), multimod_compile_fail, ['NativeRetainedFamDomMissingViews', '-v0'])
test('NativeConstrainedFamOmitPremise', extra_files(['../should_run/NativeConstrainedFamilyProvider.hs']), multimod_compile_fail, ['NativeConstrainedFamOmitPremise', '-v0'])
test('NativeConstrainedFamQualifiers', extra_files(['../should_run/NativeConstrainedFamilyProvider.hs']), multimod_compile_fail, ['NativeConstrainedFamQualifiers', '-v0'])
test('NativeConstrainedFamEqScopeWrong', extra_files(['../should_run/NativeConstrainedFamilyProvider.hs']), multimod_compile_fail, ['NativeConstrainedFamEqScopeWrong', '-v0'])
test('NativeConstrainedFamImprovedOwner', extra_files(['../should_run/NativeConstrainedFamilyProvider.hs']), multimod_compile_fail, ['NativeConstrainedFamImprovedOwner', '-v0'])
test('NativeConstrainedFamExplicitPrefix', extra_files(['../should_run/NativeConstrainedFamilyProvider.hs']), multimod_compile_fail, ['NativeConstrainedFamExplicitPrefix', '-v0'])
test('NativeConstrainedFamPartialScope', [req_th, extra_files(['../should_run/NativeConstrainedFamilyProvider.hs'])], multimod_compile_fail, ['NativeConstrainedFamPartialScope', '-v0'])
test('NativeConstrainedFamInstanceAndLocal', extra_files(['../should_run/NativeConstrainedFamilyProvider.hs']), multimod_compile_fail, ['NativeConstrainedFamInstanceAndLocal', '-v0'])
test('NativeConstrainedFamDerivedNoProj', extra_files(['../should_run/NativeConstrainedFamilyProvider.hs']), multimod_compile_fail, ['NativeConstrainedFamDerivedNoProj', '-v0'])
test('NativeConstrainedFamMissingEq', extra_files(['../should_run/NativeConstrainedFamilyProvider.hs']), multimod_compile_fail, ['NativeConstrainedFamMissingEq', '-v0'])
test('NativeConstrainedFamMissingBinder', normal, compile_fail, [''])
test('NativeConstrainedFamUnsatElem', extra_files(['../should_run/NativeConstrainedFamilyProvider.hs']), multimod_compile_fail, ['NativeConstrainedFamUnsatElem', '-v0'])
test('NativeIndexedForEachStrictGadt', extra_files(['../should_run/NativeIndexedForEachCtorProvider.hs']), multimod_compile_fail, ['NativeIndexedForEachStrictGadt', '-v0'])
test('NativeIndexedForEachWrongIndex', extra_files(['../should_run/NativeIndexedForEachCtorProvider.hs']), multimod_compile_fail, ['NativeIndexedForEachWrongIndex', '-v0'])
test('NativeIndexedForEachBadProof', extra_files(['../should_run/NativeIndexedForEachCtorProvider.hs']), multimod_compile_fail, ['NativeIndexedForEachBadProof', '-v0'])
test('NativeIndexedForEachUnliftedField', extra_files(['../should_run/NativeIndexedForEachCtorProvider.hs']), multimod_compile_fail, ['NativeIndexedForEachUnliftedField', '-v0'])
test('NativeIndexedForEachFunField', extra_files(['../should_run/NativeIndexedForEachCtorProvider.hs']), multimod_compile_fail, ['NativeIndexedForEachFunField', '-v0'])
test('NativeComposedWrongProof', extra_files(['../should_run/NativeComposedIsoFields.hs']), multimod_compile_fail, ['NativeComposedWrongProof', '-v0'])
test('NativeComposedWrongProofSingle', extra_files(['../should_run/NativeComposedIsoFields.hs']), multimod_compile_fail, ['NativeComposedWrongProofSingle', '-v0'])
test('NativeComposedRecursiveLocal', extra_files(['../should_run/NativeComposedIsoFields.hs']), multimod_compile_fail, ['NativeComposedRecursiveLocal', '-v0'])
test('NativeComposedBangReject', extra_files(['../should_run/NativeComposedIsoFields.hs']), multimod_compile_fail, ['NativeComposedBangReject', '-v0'])
test('NativeComposedStrictExtReject', extra_files(['../should_run/NativeComposedIsoFields.hs']), multimod_compile_fail, ['NativeComposedStrictExtReject', '-v0'])
test('NativeComposedRuleDirect', extra_files(['../should_run/NativeComposedIsoFields.hs']), multimod_compile_fail, ['NativeComposedRuleDirect', '-v0 -O2'])
test('NativeComposedRuleWhere', extra_files(['../should_run/NativeComposedIsoFields.hs']), multimod_compile_fail, ['NativeComposedRuleWhere', '-v0 -O2'])
test('NativeComposedOrphanRule', extra_files(['../should_run/NativeComposedIsoFields.hs', 'NativeComposedOrphanRule_Helper.hs']), multimod_compile_fail, ['NativeComposedOrphanRule', '-v0 -O2'])
test('NativeComposedOrphanRuleSigned', extra_files(['../should_run/NativeComposedIsoFields.hs', 'NativeComposedOrphanRuleSigned_Helper.hs']), multimod_compile_fail, ['NativeComposedOrphanRuleSigned', '-v0 -O2'])
test('NativeProposal378NoWriteSourceEqs', extra_files(['NativeProposal378NoWriteSourceEqs_Prov.hs']), multimod_compile_fail, ['NativeProposal378NoWriteSourceEqs', '-v0'])
test('NativeProposal378ForEachInValExpr', extra_files(['../should_run/NativeProposal378SyntaxAndFlagsProvider.hs']), multimod_compile_fail, ['NativeProposal378ForEachInValExpr', '-v0'])
test('NativeProposal378BadVisBraces', normal, compile_fail, [''])
test('NativeProposal378PunRejected', normal, compile_fail, [''])
test('NativeTypeLambdaWrongTarget', normal, compile_fail, [''])
test('NativeTypeLambdaBadInverseU', normal, compile_fail, [''])
test('NativeTypeLambdaBadRigidSkolemsU', normal, compile_fail, [''])
test('NativeTypeLambdaBadFixedUToM', normal, compile_fail, [''])
test('NativeSameModHidePlug', normal, compile_fail, [''])
test('NativeSameModHideSubstSingle', normal, compile_fail, [''])
test('NativeSameModHideExts', normal, compile_fail, [''])
test('NativeSameModHideNamedSingleSubst', normal, compile_fail, [''])
test('NativeSameModLocalRulePlug', normal, compile_fail, ['-O2 -Wno-inline-rule-shadowing'])
test('NativeSameModLocalRuleSubst', normal, compile_fail, ['-O2 -Wno-inline-rule-shadowing'])
test('NativeSameModLocalRuleHelper', normal, compile_fail, ['-O2 -Wno-inline-rule-shadowing'])
test('NativeSameModRuleNamedSingleSubst', normal, compile_fail, ['-O2 -Wno-inline-rule-shadowing'])
test('NativeSameModSpecialisePlug', normal, compile_fail, ['-O2'])
test('NativeSameModStrictSubst', normal, compile_fail, ['-O2'])
test('NativeSameModWrongSubst', normal, compile_fail, ['-O2'])
test('NativeSameModWrongPlug', normal, compile_fail, ['-O2'])
test('NativeSameModHpcReject', normal, compile_fail, ['-fhpc'])
test('LogicalHpcOperand', [only_ways(['normal'])], compile_fail,
     ['-fhpc -fno-diagnostics-show-caret'])
test('LogicalBinderShapes', [only_ways(['normal'])], compile_fail, ['-fno-diagnostics-show-caret'])
test('NativeSameModBadCaptureTarget', normal, compile_fail, [''])
test('NativeSameModOrphanBootRule', extra_files(['NativeSameModOrphanBootRule.hs-boot', 'NativeSameModOrphanBootRule_Orphan.hs']), multimod_compile_fail, ['NativeSameModOrphanBootRule', '-v0'])
test('NativeRetainedPolyWrongAnnotDomain', extra_files(['../should_run/NativeRetainedPolyAndInlineGadtProvider.hs']), multimod_compile_fail, ['NativeRetainedPolyWrongAnnotDomain', '-v0'])
test('NativeRetainedPolyWrongAnnotCtor', extra_files(['../should_run/NativeRetainedPolyAndInlineGadtProvider.hs']), multimod_compile_fail, ['NativeRetainedPolyWrongAnnotCtor', '-v0'])
test('NativeRetainedPolyUntouchableGadt', extra_files(['../should_run/NativeRetainedPolyAndInlineGadtProvider.hs']), multimod_compile_fail, ['NativeRetainedPolyUntouchableGadt', '-v0'])
test('NativeRetainedCastBadBetaTarget', extra_files(['../should_run/NativeRetainedCastSourceCallProvider.hs']), multimod_compile_fail, ['NativeRetainedCastBadBetaTarget', '-v0'])
test('NativeLargeElimNonTermBase', normal, compile_fail, [''])
test('NativeLargeElimNonTermStep', normal, compile_fail, [''])
test('NativeLargeElimMutualCycle', normal, compile_fail, [''])
test('NativeLargeElimSameModHiddenFun', normal, compile_fail, [''])
test('NativeLargeElimRuleConflict', normal, compile_fail, ['-O2'])
test('NativeProposal378BadInferredAppImported', extra_files(['../should_run/NativeProposal378QuantifiersProvider.hs']), multimod_compile_fail, ['NativeProposal378BadInferredAppImported', '-v0'])
test('NativeProposal378BadInferredAppLocal', extra_files(['../should_run/NativeProposal378QuantifiersProvider.hs']), multimod_compile_fail, ['NativeProposal378BadInferredAppLocal', '-v0'])
test('NativeProposal378BadInferredPat', extra_files(['../should_run/NativeProposal378QuantifiersProvider.hs']), multimod_compile_fail, ['NativeProposal378BadInferredPat', '-v0'])
test('NativeProposal378BadUnmatchableToMatchable', normal, compile_fail, [''])
test('NativeAutoNumUncertified', normal, compile_fail, [''])
test('NativeAutoNumOptInOff', extra_files(['../should_run/NativeAutoNumLiteralsProvider.hs']), multimod_compile_fail, ['NativeAutoNumOptInOff', '-v0'])
test('NativeAutoNumUnsatFixedU', normal, compile_fail, [''])
test('NativeProposal378BadSelfLocalSig', extra_files(['../should_run/NativeProposal378PatternsAndT2TProvider.hs']), multimod_compile_fail, ['NativeProposal378BadSelfLocalSig', '-v0'])
test('NativeProposal378BadInferredConField', extra_files(['../should_run/NativeProposal378PatternsAndT2TProvider.hs']), multimod_compile_fail, ['NativeProposal378BadInferredConField', '-v0'])
test('NativeDataHeraldNoExplicitNsTy', normal, compile_fail, [''])
test('NativeDataHeraldNoExplicitNsExp', normal, compile_fail, [''])
test('NativeDataHeraldPunKindMismatch', extra_files(['../should_run/NativeDataHeraldInTypesProvider.hs']), multimod_compile_fail, ['NativeDataHeraldPunKindMismatch', '-v0'])
test('NativeDataHeraldUnadornedPunRta', extra_files(['../should_run/NativeDataHeraldInTypesProvider.hs']), multimod_compile_fail, ['NativeDataHeraldUnadornedPunRta', '-v0'])
test('NativeMutualLargeElimNonExhaustive', normal, compile_fail, [''])
test('NativeMutualLargeElimNonDecreasing', normal, compile_fail, [''])
test('NativeMutualLargeElimHiddenSynCycle', normal, compile_fail, [''])
test('NativeMutualLargeElimBadHeaderKind', normal, compile_fail, [''])
test('NativeJointLargeElimKindCycle', normal, compile_fail, ['-XGHC2024'])
test('NativeJointLargeElimSplice', normal, compile_fail, ['-XGHC2024'])
test('NativeMutualLargeElimRuled', normal, compile_fail, ['-fenable-rewrite-rules'])
test('NativeParamRecUpdatePinnedMismatch', extra_files(['../should_run/NativeParamDependentRecordUpdateProvider.hs']), multimod_compile_fail, ['NativeParamRecUpdatePinnedMismatch', '-v0'])
test('NativeParamRecUpdateInconsistent', extra_files(['../should_run/NativeParamDependentRecordUpdateProvider.hs']), multimod_compile_fail, ['NativeParamRecUpdateInconsistent', '-v0'])
test('NativeParamRecUpdateMissingPayload', extra_files(['../should_run/NativeParamDependentRecordUpdateProvider.hs']), multimod_compile_fail, ['NativeParamRecUpdateMissingPayload', '-v0'])
test('NativeParamRecUpdateWrongReceiver', extra_files(['../should_run/NativeParamDependentRecordUpdateProvider.hs']), multimod_compile_fail, ['NativeParamRecUpdateWrongReceiver', '-v0'])
test('NativeUnboxedCharPrimDisabled', normal, compile_fail, [''])
test('NativeUnboxedCharPrimEscape', normal, compile_fail, [''])
test('NativeUnboxedTupleDisabled', normal, compile_fail, [''])
test('NativeDataFamilyConstrainedCon', normal, compile_fail, [''])
test('NativeRetainedFamilyBadEquality',
     extra_files(['../should_run/NativeRetainedFamilyProvider.hs']),
     multimod_compile_fail, ['NativeRetainedFamilyBadEquality', '-v0'])
test('NativeRetainedFamilyClassPromotion',
     [extra_files(['../should_run/NativeRetainedFamilyClassProvider.hs']),
      grep_errmsg(r'(GHC-28374|it has an unpromotable context)', [1])],
     multimod_compile_fail, ['NativeRetainedFamilyClassPromotion', '-v0'])
test('NativeDataFamilyDisabledNewtype', normal, compile_fail, [''])
test('NativeStandaloneConstrainedBadClient', extra_files(['../should_run/NativeStandaloneConstrainedFamilyProvider.hs']), multimod_compile_fail, ['NativeStandaloneConstrainedBadClient', '-v0'])
test('NativeStandaloneConstrainedBadEq', extra_files(['../should_run/NativeStandaloneConstrainedFamilyProvider.hs']), multimod_compile_fail, ['NativeStandaloneConstrainedBadEq', '-v0'])
test('NativeStandaloneConstrainedDisabled', normal, compile_fail, [''])
test('NativeSuperclassAmbiguousCall', extra_files(['../should_run/NativeTypeCaseDotSectionsProvider.hs']), multimod_compile_fail, ['NativeSuperclassAmbiguousCall', '-v0'])
test('NativeSuperclassMissingCall', extra_files(['../should_run/NativeTypeCaseDotSectionsProvider.hs']), multimod_compile_fail, ['NativeSuperclassMissingCall', '-v0'])
test('NativeSuperclassAmbiguousSig', extra_files(['../should_run/NativeTypeCaseDotSectionsProvider.hs']), multimod_compile_fail, ['NativeSuperclassAmbiguousSig', '-v0'])
test('NativeSuperclassMissingSig', extra_files(['../should_run/NativeTypeCaseDotSectionsProvider.hs']), multimod_compile_fail, ['NativeSuperclassMissingSig', '-v0'])
test('NativeAbsurdForEachZipBad', normal, compile_fail, ['-Werror=incomplete-patterns'])
test('NativeAbsurdForEachTriBad', normal, compile_fail, ['-Werror=incomplete-patterns'])
test('NativeAbsurdForEachLazyWitness', normal, compile_fail, ['-Werror=incomplete-patterns'])
test('NativePartialRetainedOpaque', normal, compile_fail, [''])
test('NativePartialRetainedOpaqueO2', [extra_files(['NativePartialRetainedOpaque.hs'])], multimod_compile_fail, ['NativePartialRetainedOpaque', '-v0 -O2'])
test('NativePartialRetainedOpaqueNoCode', [extra_files(['NativePartialRetainedOpaque.hs'])], multimod_compile_fail, ['NativePartialRetainedOpaque', '-v0 -fno-code'])
test('NativeNestedRetainedMissing', normal, compile_fail, ['-Werror=incomplete-patterns'])
test('NativeNestedRetainedLinearFail', normal, compile_fail, ['-fmax-errors=20'])
test('NativeLinearForEachDiscard', extra_files(['../should_run/NativeLinearForEachAndExtendedLetProvider.hs']), multimod_compile_fail, ['NativeLinearForEachDiscard', '-v0 -dsuppress-uniques'])
test('NativeLinearForEachDup', extra_files(['../should_run/NativeLinearForEachAndExtendedLetProvider.hs']), multimod_compile_fail, ['NativeLinearForEachDup', '-v0'])
test('NativeLinearForEachCallerDup', extra_files(['../should_run/NativeLinearForEachAndExtendedLetProvider.hs']), multimod_compile_fail, ['NativeLinearForEachCallerDup', '-v0'])
test('NativeExtendedLetSelfRecSyn', normal, compile_fail, [''])
test('NativeExtendedLetMutualRecSyn', normal, compile_fail, [''])
test('NativeExtendedLetUnusedIllKinded', normal, compile_fail, [''])
test('NativeExtendedLetUndersaturated', normal, compile_fail, [''])
test('NativeExtendedLetDisabled', normal, compile_fail, [''])
test('NativeTypeLamDisabled', normal, compile_fail, [''])
test('NativeExistsPackDisabled', normal, compile_fail, [''])
test('NativeDepComposeHangInvisibleCong', extra_files(['../should_run/NativeDepComposeListDefs.hs']), multimod_compile_fail, ['NativeDepComposeHangInvisibleCong', '-v0'])
test('NativeVoidAbsurdStuckBranch', normal, compile_fail, [''])
test('NativeTypeLambdaDuplicate', normal, compile_fail, [''])
test('NativeTypeLambdaDisabled', normal, compile_fail, [''])
test('NativeTypeLambdaMatchableBad', normal, compile_fail, [''])
test('NativeTypeLambdaConflict', extra_files(['../should_run/TypeLambda.hs', '../should_run/SchemaColumns.hs']), multimod_compile_fail, ['NativeTypeLambdaConflict', '-v0'])
test('NativeLocalOpenCycle', normal, compile_fail, [''])
test('NativeOpenFilterGivenControls', extra_files(['../should_run/PreludeMapLengthSize.hs', '../should_run/PreludeMapLengthSource.hs', '../should_run/PreludeFilterSource.hs', '../should_run/PreludeFilterProof.hs', '../should_run/PreludeFilterLengthProof.hs']), multimod_compile_fail, ['NativeOpenFilterGivenControls', '-v0 -O1 -fenable-rewrite-rules -fzap-coercions -fmax-errors=20'])
test('NativeIndexedIsoOperandFail', normal, compile_fail, [''])
test('NativeOpenPrimitiveReadbackWrong',
     [extra_files(['../should_run/NativeOpenPrimitiveReadbackProvider.hs']),
      grep_errmsg(r'(GHC-[0-9]{5})', [1])],
     multimod_compile_fail, ['NativeOpenPrimitiveReadbackWrong', '-XGHC2024 -O0 -v0'])
test('NativeSameModClosedBoom', [req_interp, req_rts_linker], compile_fail, [config.ghc_th_way_flags])
test('NativeSameModClosedIllTyped', [req_interp, req_rts_linker], compile_fail, [config.ghc_th_way_flags])
test('NativeClosedReturnedPairFalseProof', [req_interp, req_rts_linker, extra_files(['../should_run/NativeClosedReturnedPairLib.hs'])], multimod_compile_fail, ['NativeClosedReturnedPairFalseProof', '-v0 ' + config.ghc_th_way_flags])
test('NativeDepCaseKindDependentLeak', normal, compile_fail, [''])

test('NativeOpenCharReadbackWrong',
     extra_files(['../should_run/NativeOpenCharReadbackProvider.hs']),
     multimod_compile_fail, ['NativeOpenCharReadbackWrong', '-XGHC2024 -O0 -v0'])
test('NativeOpenCharReadbackHidden',
     extra_files(['../should_run/NativeOpenCharReadbackProvider.hs']),
     multimod_compile_fail, ['NativeOpenCharReadbackHidden', '-XGHC2024 -O0 -v0'])
test('NativeOpenCharPairWrong',
     [extra_files(['../should_run/NativeOpenCharReadbackProvider.hs']),
      grep_errmsg(r'(GHC-[0-9]{5})', [1])],
     multimod_compile_fail, ['NativeOpenCharPairWrong', '-XGHC2024 -O0 -v0'])
test('CoinductiveRequiresSizedTypesFail', normal, compile_fail, [''])
test('CoinductiveIllegalPragmaFail', normal, compile_fail, [''])
test('CoinductiveNotLocalFail', normal, compile_fail, [''])
test('CoinductiveNegPosFail', normal, compile_fail, [''])
test('CoinductiveStrictFail', normal, compile_fail, [''])
test('CoinductiveStrictDataFail', normal, compile_fail, [''])
test('CoinductiveInductiveConsumeFail', normal, compile_fail, [''])
test('CoinductiveIfaceInductiveConsumeFail',
     [only_ways(['normal']), extra_files(['../should_compile/CoinductiveIfaceProvider.hs'])],
     multimod_compile_fail, ['CoinductiveIfaceInductiveConsumeFail', '-v0'])
test('CoinductiveBootMismatchFail',
     [only_ways(['normal']), extra_files(['CoinductiveBootMismatchFail.hs-boot', 'CoinductiveBootMismatchUse.hs'])],
     multimod_compile_fail, ['CoinductiveBootMismatchFail', '-v0'])

test('SizedAgda1946Fail', normal, compile_fail, ['-package ghc-experimental'])
test('SizedAgda1946ElimFail', normal, compile_fail, ['-package ghc-experimental'])
test('SizedAgda2820Fail', normal, compile_fail, ['-package ghc-experimental'])
test('SizedAgda3026Fail', normal, compile_fail, ['-package ghc-experimental'])
test('SizedEvensFail', normal, compile_fail, ['-package ghc-experimental'])
test('SizedCoerceShrinkFail', normal, compile_fail, ['-package ghc-experimental'])
test('SizedNonInspectionFail', normal, compile_fail, ['-package ghc-experimental'])
test('SizedNonUniformFail', normal, compile_fail, ['-package ghc-experimental'])
test('SizedDisabledFail', normal, compile_fail, ['-package ghc-experimental'])
test('SizedTypeParamPolarityVoidFail', normal, compile_fail,
     ['-Werror=non-total -dcore-lint -dstg-lint -package ghc-experimental'])
test('SizedMutualNonRegularPolarityFail', normal, compile_fail, ['-package ghc-experimental'])
test('SizedExistsGadtPolarityFail', normal, compile_fail, ['-package ghc-experimental'])
test('SizedMultiParamVarianceFail', normal, compile_fail, ['-package ghc-experimental'])
test('SizedImplicitSubFail', normal, compile_fail, ['-package ghc-experimental'])
test('SizedImplicitSubCompatFail', normal, compile_fail, ['-package ghc-experimental'])
test('SizedIfaceShrinkFail',
     [only_ways(['normal']), extra_files(['../should_compile/SizedIfaceProvider.hs'])],
     multimod_compile_fail, ['SizedIfaceShrinkFail', '-v0 -package ghc-experimental'])
test('SizedExtKindFail', normal, compile_fail, ['-package ghc-experimental'])
test('SizedExtCloseCoFail', normal, compile_fail, ['-package ghc-experimental'])
test('SizedExtInspectFail', normal, compile_fail, ['-package ghc-experimental'])
test('SizedExtDeclFail', normal, compile_fail, ['-package ghc-experimental'])
test('SizedExtSolverFail', normal, compile_fail, ['-package ghc-experimental'])
test('SizedExtCoerceFail', normal, compile_fail, ['-package ghc-experimental'])
test('GadtFixedIndexStrictFail',
     [extra_files(['GadtFixedIndexStrictLib.hs'])],
     multimod_compile_fail, ['GadtFixedIndexStrictFail', '-v0 -O0 -dcore-lint'])
test('DesugaredRowsRuleFail',
     [only_ways(['normal']), extra_files(['DesugaredRowsRuleLib.hs'])],
     multimod_compile_fail, ['DesugaredRowsRuleFail', '-v0 -O1 -dcore-lint'])
test('DesugaredRowsRuleFailO2',
     [only_ways(['normal']), extra_files(['DesugaredRowsRuleLib.hs', 'DesugaredRowsRuleFail.hs'])],
     multimod_compile_fail, ['DesugaredRowsRuleFail', '-v0 -O2 -dcore-lint'])
test('DesugaredRowsTransRuleFail',
     [only_ways(['normal']), extra_files(['DesugaredRowsTransRuleLib.hs', 'DesugaredRowsTransRuleMid.hs'])],
     multimod_compile_fail, ['DesugaredRowsTransRuleFail', '-v0 -O1 -dcore-lint'])
test('DesugaredRowsTransRuleFailO2',
     [only_ways(['normal']), extra_files(['DesugaredRowsTransRuleLib.hs', 'DesugaredRowsTransRuleMid.hs', 'DesugaredRowsTransRuleFail.hs'])],
     multimod_compile_fail, ['DesugaredRowsTransRuleFail', '-v0 -O2 -dcore-lint'])
test('RetainedTeleProofFail',
     [extra_files(['RetainedTeleProofFailLib.hs'])],
     multimod_compile_fail, ['RetainedTeleProofFail', '-v0 -O0 -dcore-lint'])
test('GadtFixedIndexTeleFail',
     [extra_files(['GadtFixedIndexTeleDef.hs', 'GadtFixedIndexTeleMid.hs'])],
     multimod_compile_fail, ['GadtFixedIndexTeleFail', '-v0 -O1 -dcore-lint'])
test('GadtFixedIndexWrapperFail',
     [extra_files(['GadtFixedIndexWrapperLib.hs'])],
     multimod_compile_fail, ['GadtFixedIndexWrapperFail', '-v0 -O1 -dcore-lint'])
test('RetainedTeleZappedFail',
     [extra_files(['RetainedTeleZappedFailLib.hs'])],
     multimod_compile_fail, ['RetainedTeleZappedFail', '-v0 -O0 -dcore-lint'])
test('RetainedTeleZappedFailO1',
     [only_ways(['normal']), extra_files(['RetainedTeleZappedFailLib.hs', 'RetainedTeleZappedFail.hs'])],
     multimod_compile_fail, ['RetainedTeleZappedFail', '-v0 -O1 -dcore-lint'])
test('RetainedLargeElimNegFail',
     [extra_files(['RetainedLargeElimNegLib.hs'])],
     multimod_compile_fail, ['RetainedLargeElimNegFail', '-v0 -O0 -dcore-lint'])
test('CharCaseHiddenConFail',
     [extra_files(['CharCaseHiddenConLib.hs', 'CharCaseHiddenConMid.hs'])],
     multimod_compile_fail, ['CharCaseHiddenConFail', '-v0 -O0 -dcore-lint'])
test('ZapCheckCastKind', normal, compile_fail, ['-dcore-lint'])
test('PromotedConFieldForgetBad', normal, compile_fail, [''])
test('EtaForgetDistinct',
     [extra_files(['../should_compile/EtaForgetBase.hs', '../should_compile/EtaForgetA.hs']),
      grep_errmsg(r'^(EtaForgetDistinct\.hs:\d+:\d+: error: \[GHC-[0-9]{5}\])', [1])],
     multimod_compile_fail, ['EtaForgetDistinct', '-v0'])
test('ForallMatchabilityContext', normal, compile_fail, [''])
test('PromotedConFieldNoDepErr',
     [only_ways(['normal']),
      extra_files(['PromotedConFieldNoDepLib.hs', 'PromotedConFieldNoDepErr.hs'])],
     multimod_compile_fail, ['PromotedConFieldNoDepErr', '-v0'])
test('PromotedConFieldPolyWildcard',
     [only_ways(['normal']),
      extra_files(['PromotedConFieldNoDepLib.hs', 'PromotedConFieldPolyWildcard.hs'])],
     multimod_compile_fail, ['PromotedConFieldPolyWildcard', '-v0'])
test('RetainedRefineFalseLaw',
     [extra_files(['../should_compile/RetainedFieldTableLib.hs'])],
     multimod_compile_fail, ['RetainedRefineFalseLaw', '-v0 -dcore-lint'])
test('RetainedRefineWrongFields',
     [extra_files(['../should_compile/RetainedFieldTableLib.hs'])],
     multimod_compile_fail, ['RetainedRefineWrongFields', '-v0 -dcore-lint'])
test('RetainedRefineWrongFieldEqn',
     [extra_files(['../should_compile/RetainedFieldTableLib.hs'])],
     multimod_compile_fail, ['RetainedRefineWrongFieldEqn', '-v0 -dcore-lint'])
test('RetainedRefineUnsupported', normal, compile_fail, [''])
test('CaseBranchTypeAnnFail',
     [extra_files(['../should_compile/RetainedFieldTableLib.hs'])],
     multimod_compile_fail, ['CaseBranchTypeAnnFail', '-v0 -dcore-lint'])
test('RetainedConArgUnsupported', normal, compile_fail, [''])
test('NativeLocalWildcardTypeSynonymFail', normal, compile_fail, [''])
test('NativeTopLevelWildcardTypeSynonymFail', normal, compile_fail, [''])
test('NativeExistsPatSynResultFail', normal, compile_fail, [''])
test('NativeExistsPatSynPackInvertFail', normal, compile_fail, [''])
test('TotalityEqConstraintRecFail',
     [grep_errmsg(r'(Binding .(?:badEqSelf|badEqLoop|badEqGrow|badEqEvidence). has a TOTAL pragma, but could not be verified as total)', [1])],
     compile_fail, ['-O0 -Werror=non-total'])
test('TotalityGadtRebuildFail',
     [grep_errmsg(r'(Binding .(?:badRebuildSame|badRebuildGrow|badRebuildVecSame|badRebuildErrField). has a TOTAL pragma, but could not be verified as total)', [1])],
     compile_fail, ['-O0 -Werror=non-total'])
test('TotalityPrimOpsFail',
     [grep_errmsg(r'(Binding .(?:badQuotZero|badQuotNegOne|badRemZero|badRemNegOne|badQuotRemNegOne|badQuotVar|badQuotInt8NegOne|badQuotWordZero|badQuotWordVar|badQuotRemWord2|badShiftNeg|badShiftTooBig|badShiftVar|badSraNeg|badSraTooBig|badShiftWord8TooBig|badChrNeg|badChrTooBig|badChrVar|badMutVar|badReadTVar|badWriteTVar). has a TOTAL pragma, but could not be verified as total)', [1])],
     compile_fail, ['-O0 -Werror=non-total'])
test('TotalityRetryConsistency', normal, compile_fail, ['-O0 -Werror=non-total'])
test('TotalityRetryConsistencyO1',
     [only_ways(['normal']), extra_files(['TotalityRetryConsistency.hs'])],
     multimod_compile_fail, ['TotalityRetryConsistency', '-v0 -O1 -Werror=non-total'])
test('TotalityUnsatisfiableFail',
     [grep_errmsg(r'(Binding .(?:badUnsatErr|badUnsatCoerce). has a TOTAL pragma, but could not be verified as total)', [1])],
     compile_fail, ['-O0 -Werror=non-total'])
test('TotalityEmptyFamilyPosFail',
     [grep_errmsg(r'(Datatype .(?:BadEmp|BadEmpArrow|BadEmpWrap|BadOpen). is not strictly positive)', [1])],
     compile_fail, ['-O0 -Werror=non-total'])
test('TotalityEmptyFamilyPosAttackB',
     [only_ways(['normal']), extra_files(['TotalityEmptyFamilyPosAttackA.hs', 'TotalityEmptyFamilyPosAttackB.hs']),
      grep_errmsg(r'(Datatype .(?:BadWithheldT|BadWithheldU). is not strictly positive)', [1])],
     multimod_compile_fail, ['TotalityEmptyFamilyPosAttackB', '-v0 -O0 -Werror=non-total'])
test('TotalityAbstractClosedFail',
     [only_ways(['normal']), extra_files(['TotalityAbstractClosedBoot.hs-boot', 'TotalityAbstractClosedBoot.hs', 'TotalityAbstractClosedFail.hs']),
      grep_errmsg(r'(Datatype .BadAbstract. is not strictly positive)', [1])],
     multimod_compile_fail, ['TotalityAbstractClosedBoot', '-v0 -O0 -Werror=non-total'])
test('TotalityPositivityIndexFail',
     [grep_errmsg(r'(Datatype .(?:BadEqVal|BadEqIndex|BadPromNeg|BadPromEx). is not strictly positive)', [1])],
     compile_fail, ['-O0 -Werror=non-total'])
test('TotalityForeachCoverageFail',
     [grep_errmsg(r'(Binding .(?:badMissingFS|badForEachType|badTypeData|badPartialApp). has a TOTAL pragma, but could not be verified as total)', [1])],
     compile_fail, ['-O0 -Werror=non-total'])
test('ThTypeLetProductQuoteFail',
     [req_th, req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['ThTypeLetProductQuoteFailLib.hs']),
      grep_errmsg(r'(The data constructor .(?:Just|MkPair2).|Expected kind .Pair2 )', [1])],
     multimod_compile_fail, ['ThTypeLetProductQuoteFail', '-v0 ' + config.ghc_th_way_flags])
test('RetainedSortedRefineUnsupported', normal, compile_fail, [''])
test('TotalityDictFootprintsFail',
     [only_ways(['normal']), extra_files(['TotalityDictFootprintsFailProv.hs'])],
     multimod_compile_fail, ['TotalityDictFootprintsFail', '-v0 -O0 -fwrite-interface -fwrite-totality'])
test('RetainedConResultIndexBad', [only_ways(['normal'])], compile_fail, [''])
test('RetainedSortedConArgFail',
     [extra_files(['../should_compile/RetainedSortedRefineLib.hs'])],
     multimod_compile_fail, ['RetainedSortedConArgFail', '-v0 -dcore-lint'])
test('GadtListLitBuildRuleFail',
     [only_ways(['normal'])],
     compile_fail, ['-O1'])
test('GadtListLitBuildRuleClientFail',
     [only_ways(['normal']),
      extra_files(['../should_compile/GadtListLitO1CertLateLib.hs'])],
     multimod_compile_fail, ['GadtListLitBuildRuleClientFail', '-v0 -O1'])
test('NativeLocalListLitRecRuleFail', normal, compile_fail, ['-O1 -fenable-rewrite-rules'])
test('PublicTableBootImportFail',
     [only_ways(['normal']),
      extra_files(['PublicTableBootImportFailBoot.hs-boot', 'PublicTableBootImportFailBoot.hs', 'PublicTableBootImportFailMid.hs', 'PublicTableBootImportFail.hs'])],
     multimod_compile_fail, ['PublicTableBootImportFail', '-v0 -O0'])
test('RetainedGadtCastConArgFail',
     [only_ways(['normal']), grep_errmsg(r'(\[GHC-83605\])', [1])],
     compile_fail, ['-O0'])
test('TotalityTrustedTotalFail',
     [only_ways(['normal']),
      extra_files(['../should_compile/TotalityTrustedProv.hs', '../should_compile/TotalityTrustedModProv.hs'])],
     multimod_compile_fail, ['TotalityTrustedTotalFail', '-v0 -O0 -fwrite-interface -fwrite-totality -Werror=non-total'])
test('TotalityTrustedModSelfTotalFail',
     [only_ways(['normal'])],
     compile_fail, ['-O0 -Werror=non-total'])
test('TotalityPragmasGroupFail',
     [only_ways(['normal']),
      extra_files(['../should_compile/TotalityTrustedProv.hs', '../should_compile/TotalityTrustedModProv.hs'])],
     multimod_compile_fail, ['TotalityPragmasGroupFail', '-v0 -O0 -fwrite-interface -fwrite-totality -Werror=non-total -Werror=totality-pragmas'])
test('TotalityTrustedOnlyFail',
     [only_ways(['normal']),
      extra_files(['../should_compile/TotalityTrustedProv.hs', '../should_compile/TotalityTrustedModProv.hs'])],
     multimod_compile_fail, ['TotalityTrustedOnlyFail', '-v0 -O0 -fwrite-interface -fwrite-totality -Werror=non-total -Werror=trusted-pragmas'])
test('TotalityTrustedModEmptyFail',
     [only_ways(['normal'])],
     compile_fail, ['-O0 -Werror=totality-pragmas'])
test('TotalityTrustedNoDependentTypesFail',
     [only_ways(['normal'])],
     compile_fail, ['-Werror=unrecognised-pragmas'])
test('TotalityBootCycleSelfFail',
     [only_ways(['normal']),
      extra_files(['TotalityBootCycleSelfFail.hs-boot', 'TotalityBootCycleSelfA.hs'])],
     multimod_compile_fail, ['TotalityBootCycleSelfFail', '-v0 -O0 -fwrite-interface -fwrite-totality -Werror=non-total'])
test('TotalityBootCycleCFail',
     [only_ways(['normal']),
      extra_files(['TotalityBootCycleB.hs-boot', 'TotalityBootCycleA.hs', 'TotalityBootCycleB.hs'])],
     multimod_compile_fail, ['TotalityBootCycleCFail', '-v0 -O0 -fwrite-interface -fwrite-totality -Werror=non-total'])
test('TotalityBootDoubleFail',
     [only_ways(['normal']),
      extra_files(['TotalityBootDoubleA.hs-boot', 'TotalityBootDoubleB.hs-boot',
                   'TotalityBootDoubleA.hs', 'TotalityBootDoubleB.hs'])],
     multimod_compile_fail, ['TotalityBootDoubleFail', '-v0 -O0 -fwrite-interface -fwrite-totality -Werror=non-total'])
test('TotalityBootAssumeFail',
     [only_ways(['normal']),
      extra_files(['TotalityBootAssumeB.hs-boot', 'TotalityBootAssumeA.hs', 'TotalityBootAssumeB.hs'])],
     multimod_compile_fail, ['TotalityBootAssumeFail', '-v0 -O0 -fwrite-interface -fwrite-totality -Werror=non-total'])
test('TotalityBootAssumeWarnFail',
     [only_ways(['normal']),
      extra_files(['TotalityBootAssumeB.hs-boot', 'TotalityBootAssumeA.hs', 'TotalityBootAssumeB.hs'])],
     multimod_compile_fail, ['TotalityBootAssumeWarnFail', '-v0 -O0 -fwrite-interface -fwrite-totality -Werror=non-total -Werror=totality-pragmas'])
test('TotalityIndexedRecPosFail',
     [grep_errmsg(r'(Datatype .(?:BadDirect|BadEqLink|BadHKGrow|BadHKWrap|BadEraseFam|BadUnbounded|WrapHC|WrapSwap). is not strictly positive)', [1])],
     compile_fail, ['-O0 -Werror=non-total'])
test('TotalitySealedLawPosFail',
     [grep_errmsg(r'(Datatype .(?:BadEqPoly|BadEqNoEqSpec|BadEqSingleField|BadAssoc|BadAssocNoEqSpec|BadChain|BadRetained|BadExArrow|BadBox|WrapAssoc|EqMor|InitialMor). is not strictly positive)', [1])],
     compile_fail, ['-O0 -Werror=non-total'])
test('ThCrossStageIndexFail', req_th, compile_fail, [''])
test('ThBadClassMethodHeaderFail', req_th, compile_fail, [''])
test('ThBadModifiedDeclFail', req_th, compile_fail, [''])
test('DependentLinearRetainedViolationFail', normal, compile_fail, [''])
test('DependentRebindableRetainedIntFail', normal, compile_fail, [''])
test('DependentBangPatternSoundnessFail', normal, compile_fail, [''])
test('DependentTypeDataForeachFail', normal, compile_fail, [''])
test('DependentPartialSigForeachFail', normal, compile_fail, [''])
test('DependentOverloadedListsForeachFail', normal, compile_fail, [''])
test('DependentLinearForeachPprFail', normal, compile_fail, [''])
test('DependentExplicitLevelClosedFail', normal, compile_fail, [''])
test('DependentSafeLocalClosedFail', normal, compile_fail, [''])
test('SystemDEMobileEnumerationFail',
     [only_ways(['normal']), grep_errmsg(r'(GHC-43987|GHC-89317)', [1])],
     compile_fail, [''])
test('SystemDELogicalSoundnessBypassesFail',
     [only_ways(['normal'])],
     compile_fail, [''])
test('DependentRecordDatatypeContextFail', normal, compile_fail, [''])
test('DependentRecordStrictExtFail', normal, compile_fail, [''])
test('DependentRecordStrictWitnessFail', normal, compile_fail, [''])
test('DependentRecordDerivingStockFail', normal, compile_fail, [''])
test('SizedLogicalStratificationFail',
     [only_ways(['normal'])],
     compile_fail, [''])
test('SizedLogicalResultFail',
     [only_ways(['normal'])],
     compile_fail, [''])
test('OpenWhnfNewtypeBangFail', normal, compile_fail, [''])
test('ConstrainedFamBootMismatchFail',
     [extra_files(['ConstrainedFamBootMismatchFail.hs-boot', 'ConstrainedFamBootMismatchFail_aux.hs'])],
     multimod_compile_fail, ['ConstrainedFamBootMismatchFail', '-v0'])
test('TotalitySizeSummaryFail',
     [grep_errmsg(r'(Binding .(?:badDivTerm|badDivTrust|badDivPart|badDivBot|badCoindStream|badNewtypeSizeLoop|badSplitFresh|badAbsurdLoop|badRefeed|badSneakyLocal). has a TOTAL pragma, but could not be verified as total)', [1])],
     compile_fail, ['-O0 -Werror=non-total'])
test('TotalityPartialAppRecFail',
     [grep_errmsg(r'(Binding .(?:badPartialSame|badPartialGrow). has a TOTAL pragma, but could not be verified as total)', [1])],
     compile_fail, ['-O0 -Werror=non-total'])
test('LargeElimLeftToRightFail', normal, compile_fail, ['-dcore-lint'])
test('LargeElimCaseOfFail', normal, compile_fail, ['-dcore-lint'])
test('GAcoDTsDisabled',
     [grep_errmsg(r'(\[GHC-59821\]|A codata observation requires the GAcoDTs extension\.)', [1])],
     compile_fail, [''])
test('GAcoDTsLocal',
     [grep_errmsg(r'(\[GHC-59822\]|Copattern equations must be top-level\.)', [1])],
     compile_fail, [''])
test('GAcoDTsMissing',
     [grep_errmsg(r'(\[GHC-67213\]|Missing copattern for observation .tl.)', [1])],
     compile_fail, [''])
test('GAcoDTsMixed',
     [grep_errmsg(r'(A named codata constructor must have one plain field for each observation, with matching types in observation order\.)', [1])],
     compile_fail, [''])
test('GAcoDTsUnlifted',
     [grep_errmsg(r'(A codata observation must return a lifted type\.)', [1])],
     compile_fail, [''])
test('GAcoDTsQuoteFail',
     [req_th, grep_errmsg(r'(GAcoDTs declarations are not supported in Template Haskell declaration quotations\.)', [1])],
     compile_fail, [''])
test('GAcoDTsSizedRecursion',
     [grep_errmsg(r'(repeatS: productive|\[GHC-92844\]|Binding .repeatBad. has a TOTAL pragma, but could not be verified as total: recursion does not decrease)', [1])],
     compile_fail, ['-ddump-totality -fwrite-totality -Werror=non-total'])

test('NativeLetAliasCoverageFail',
     [grep_errmsg(r'(\[GHC-62161\]|SameLenNil)', [1])],
     compile_fail, ['-Werror=incomplete-patterns'])
test('LocalWorkerWrapperFail',
     [extra_files(['../should_compile/LocalWorkerWrapperProv.hs'])],
     multimod_compile_fail, ['LocalWorkerWrapperFail', '-v0 -fmax-errors=20'])
test('LocalRecClosureFail', normal, compile_fail, ['-fmax-errors=20 -dcore-lint -dstg-lint'])
test('MutualLargeElimNonExhaustiveFail', normal, compile_fail, [''])
test('MutualLargeElimHiddenSynFail', normal, compile_fail, [''])
test('MutualLargeElimStrictFail', normal, compile_fail, [''])
test('MutualLargeElimWithheldClientFail',
     [extra_files(['../should_compile/MutualLargeElimProv.hs', 'MutualLargeElimUnexportedPeerProv.hs'])],
     multimod_compile_fail, ['MutualLargeElimWithheldClientFail', '-v0 -fmax-errors=20'])
test('NativeDepFunFnDomainEqFail', normal, compile_fail, ['-fmax-errors=20'])
test('NativeClosedUninterpGivenFail',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['../should_run/NativeClosedUninterpGivenProv.hs'])],
     multimod_compile_fail,
     ['NativeClosedUninterpGivenFail', '-v0 -O2 ' + config.ghc_th_way_flags])
test('NativeClosedUninterpSafeFail', normal, compile_fail, [''])
test('NativeClosedUninterpWrapRuleFail',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['NativeClosedUninterpWrapRuleProv.hs', 'NativeClosedUninterpWrapRuleMid.hs'])],
     multimod_compile_fail,
     ['NativeClosedUninterpWrapRuleFail', '-v0 -O0 -fenable-rewrite-rules ' + config.ghc_th_way_flags])
test('NativeClosedUninterpWrapRuleFailO2',
     [req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['NativeClosedUninterpWrapRuleProv.hs', 'NativeClosedUninterpWrapRuleMid.hs',
                   'NativeClosedUninterpWrapRuleFail.hs']),
      use_specs({'stderr': 'NativeClosedUninterpWrapRuleFail.stderr'})],
     multimod_compile_fail,
     ['NativeClosedUninterpWrapRuleFail', '-v0 -O2 ' + config.ghc_th_way_flags])
test('NativeNewtypeRCInteractionsFail', normal, compile_fail, ['-fmax-errors=20'])
test('NativeNewtypeEdgeCasesFail', normal, compile_fail, ['-fmax-errors=20'])
test('NativeMillerExistentialGivenFail', normal, compile_fail, [''])
test('DependentRecordMultiWitnessDeclFail', normal, compile_fail, ['-fmax-errors=20'])
test('DependentRecordMultiWitnessRnFail', normal, compile_fail, ['-fmax-errors=20'])
test('DependentRecordMultiWitnessStrictFail', normal, compile_fail, [''])
test('DependentRecordMultiWitnessUpdFail',
     [extra_files(['../should_run/DependentRecordMultiWitnessProv.hs'])],
     multimod_compile_fail, ['DependentRecordMultiWitnessUpdFail', '-v0 -fmax-errors=20'])
test('NativeForEachQuantConstraintFail', normal, compile_fail, ['-fmax-errors=20'])
test('NativeForEachQuantConstraintSigFail', normal, compile_fail, [''])
test('NativeForEachQuantConstraintConFail', normal, compile_fail, [''])
test('NativePatSynSourceFail',
     [extra_files(['../should_run/NativePatSynSourceLib.hs'])],
     multimod_compile_fail,
     ['NativePatSynSourceFail', '-v0 -O0 -fmax-errors=20 -Wno-incomplete-patterns'])
test('NativePatSynSourceFailO2',
     [only_ways(['normal']),
      extra_files(['../should_run/NativePatSynSourceLib.hs', 'NativePatSynSourceFail.hs']),
      use_specs({'stderr': 'NativePatSynSourceFail.stderr'})],
     multimod_compile_fail,
     ['NativePatSynSourceFail', '-v0 -O2 -fmax-errors=20 -Wno-incomplete-patterns'])
test('NativePatSynSourceWithheldFail',
     [extra_files(['../should_run/NativePatSynSourceLib.hs'])],
     multimod_compile_fail,
     ['NativePatSynSourceWithheldFail', '-v0 -O0 -fmax-errors=20'])
test('NativePatSynSourceExistFail',
     [extra_files(['../should_run/NativePatSynSourceLib.hs'])],
     multimod_compile_fail,
     ['NativePatSynSourceExistFail', '-v0'])
test('NativePatSynSourceRuleFail',
     [extra_files(['../should_run/NativePatSynSourceLib.hs'])],
     multimod_compile_fail,
     ['NativePatSynSourceRuleFail', '-v0 -O1 -Wno-inline-rule-shadowing -Wno-orphans'])
test('NativePatSynSourceViewRuleFail',
     [extra_files(['../should_run/NativePatSynSourceLib.hs'])],
     multimod_compile_fail,
     ['NativePatSynSourceViewRuleFail', '-v0 -O1 -Wno-inline-rule-shadowing -Wno-orphans'])
test('NativePatSynSourceImpRuleFail',
     [extra_files(['../should_run/NativePatSynSourceLib.hs'])],
     multimod_compile_fail,
     ['NativePatSynSourceImpRuleFail', '-v0 -O1 -Wno-inline-rule-shadowing -Wno-orphans'])
test('NativePatSynDupBinderFail', normal, compile_fail, [''])
test('NativePatSynPrivatePragmaFail',
     [extra_files(['NativePatSynPrivatePragmaProv.hs'])],
     multimod_compile_fail,
     ['NativePatSynPrivatePragmaFail', '-v0 -O0 -Wno-inline-rule-shadowing -fmax-errors=20'])
test('NativePatSynPrivatePragmaFailO2',
     [only_ways(['normal']),
      extra_files(['NativePatSynPrivatePragmaProv.hs', 'NativePatSynPrivatePragmaFail.hs']),
      use_specs({'stderr': 'NativePatSynPrivatePragmaFail.stderr'})],
     multimod_compile_fail,
     ['NativePatSynPrivatePragmaFail', '-v0 -O2 -Wno-inline-rule-shadowing -fmax-errors=20'])
test('TotalityPolyFieldSubtermFail',
     [grep_errmsg(r'(Binding .(?:badWrapId|badWrapIdLet|badSame|badRebuild|badCoind). has a TOTAL pragma, but could not be verified as total)', [1])],
     compile_fail, ['-XGHC2024 -O0 -fmax-errors=20'])
test('SynthNamesGroupsFail',
     [req_th, only_ways(['normal']), extra_files(['../should_compile/SynthNamesGroupsLib.hs'])],
     multimod_compile_fail, ['SynthNamesGroupsFail', '-v0 -dynamic'])
test('SynthNamesKindFail', only_ways(['normal']), compile_fail, ['-v0'])

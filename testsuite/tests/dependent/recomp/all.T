test('DepRecompHomeRules',
     [req_host_target_ghc, req_th, req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['recomp_home_rules'])],
     makefile_test, ['DepRecompHomeRules'])

test('DepRecompBootFunction',
     [req_host_target_ghc, req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['recomp_boot_function/run.sh'])],
     makefile_test, ['DepRecompBootFunction'])

test('DepRecompScopedDictionary',
     [req_host_target_ghc, req_th, req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['recomp_home_rules'])],
     makefile_test, ['DepRecompScopedDictionary'])

test('DepRecompTypeLambda',
     [req_host_target_ghc, req_th, req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['recomp_home_rules', '../should_run/TypeLambda.hs',
                   '../should_run/NativeTypeLambdaScope.hs',
                   '../should_run/SchemaColumns.hs'])],
     makefile_test, ['DepRecompTypeLambda'])

test('DepRecompSourceUpgrade',
     [req_host_target_ghc, req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['recomp_source_upgrade', '../should_run/CharacterCase.hs',
                   '../should_run/CharacterExport.hs',
                   '../should_run/NativeOpenCharFamily.hs'])],
     makefile_test, ['DepRecompSourceUpgrade'])

test('DepRecompMapRules',
     [req_host_target_ghc, req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['recomp_source_upgrade', '../should_run/PreludeMapLengthSize.hs',
                   '../should_run/PreludeMapLengthSource.hs',
                   '../should_run/PreludeMapSource.hs',
                   '../should_run/NativeOpenInstalledMapProducer.hs'])],
     makefile_test, ['DepRecompMapRules'])

test('DepRecompLocalOpen',
     [req_host_target_ghc, req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['recomp_source_upgrade', '../should_run/NativeLocalOpenProducer.hs',
                   '../should_run/NativeLocalOpen.hs'])],
     makefile_test, ['DepRecompLocalOpen'])

test('DepRecompImplicitExistential',
     [req_host_target_ghc, req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['../should_run/implicit-existential-source'])],
     makefile_test, ['DepRecompImplicitExistential'])

test('DepRecompClosedEval',
     [req_host_target_ghc, req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['../should_run/NativeClosedReturnedPair.hs',
                   '../should_run/NativeClosedReturnedPairLib.hs'])],
     makefile_test, ['DepRecompClosedEval'])

test('DepRecompClosedProjection',
     [req_host_target_ghc, req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['recomp_closed_eval', '../should_run/NativeClosedFamilyProjection.hs'])],
     makefile_test, ['DepRecompClosedProjection'])

test('DepRecompClosedNested',
     [req_host_target_ghc, req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['../should_run/NativeClosedListsLib.hs',
                   '../should_run/NativeOpenRetryLib.hs',
                   '../should_run/NativeClosedNestedDependencies.hs'])],
     makefile_test, ['DepRecompClosedNested'])

test('DepRecompClosedSum',
     [req_host_target_ghc, req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['../should_run/NativeClosedSumDependencies.hs',
                   '../should_run/NativeClosedSumDependenciesHelper.hs',
                   '../should_run/NativeClosedSumDependenciesInstance.hs'])],
     makefile_test, ['DepRecompClosedSum'])

test('DepRecompClosedOptimised',
     [req_host_target_ghc, req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['recomp_closed_eval', '../should_run/NativeClosedFamilyProjection.hs'])],
     makefile_test, ['DepRecompClosedOptimised'])

# Each case changes one function body in a home module, builds again with
# --make and -c, and compares the result with a clean build.
# See recomp_body_uses/run.sh.
def body_uses_test(name, case):
    test(name,
         [req_host_target_ghc, req_interp, req_rts_linker, only_ways(['normal']),
          extra_files(['recomp_body_uses/run.sh'])],
         makefile_test, ['DepRecompBodyUses CASE=' + case])

# The other modules only call the function, so GHC must not compile them again.
body_uses_test('DepRecompBodySmall', 'small')
body_uses_test('DepRecompBodyBig', 'big')
body_uses_test('DepRecompBodySmallPlain', 'small-plain')
body_uses_test('DepRecompBodyBigPlain', 'big-plain')

# Another module uses the body in a type, a proof or a source table.
body_uses_test('DepRecompBodyTable', 'table')
body_uses_test('DepRecompBodyReexport', 'reexport')
body_uses_test('DepRecompBodyConstant', 'constant')
body_uses_test('DepRecompBodyClosed', 'closed')
body_uses_test('DepRecompBodyMethod', 'method')
body_uses_test('DepRecompBodyDictionary', 'dictionary')
body_uses_test('DepRecompBodyMapper', 'mapper')
body_uses_test('DepRecompBodyPatSyn', 'patsyn')
body_uses_test('DepRecompBodyInferred', 'inferred')
body_uses_test('DepRecompBodyOptimised', 'optimised')
body_uses_test('DepRecompBodyOtherUnit', 'other-unit')
body_uses_test('DepRecompBodyOwnTable', 'own-table')
body_uses_test('DepRecompBodyUnpack', 'unpack')
body_uses_test('DepRecompBodyArgument', 'argument')
body_uses_test('DepRecompBodySynonym', 'synonym')
body_uses_test('DepRecompBodyEqualityProof', 'equality-proof')
body_uses_test('DepRecompBodyRule', 'rule')
body_uses_test('DepRecompBodyWithhold', 'withhold')
body_uses_test('DepRecompBodyNoTable', 'no-table')
body_uses_test('DepRecompBodyNewTable', 'new-table')
body_uses_test('DepRecompBodyArity', 'arity')
body_uses_test('DepRecompBodyShape', 'shape')

# The edit also changes the certificate of a finite result in the interface.
body_uses_test('DepRecompBodyCertificate', 'certificate')
body_uses_test('DepRecompBodyCertificateLogical', 'certificate-logical')

test('DepDefinitionStamps',
     [req_host_target_ghc, only_ways(['normal']),
      extra_files(['definition_stamps/Stamps.hs', 'definition_stamps/run.sh'])],
     makefile_test, ['DepDefinitionStamps'])

# See recomp_rule_flag/run.sh.
test('DepRecompRuleFlag',
     [req_host_target_ghc, only_ways(['normal']),
      extra_files(['recomp_rule_flag/run.sh'])],
     makefile_test, ['DepRecompRuleFlag'])

# The interface of a module does not depend on the uniques. See stable_names/run.sh.
test('DepStableNames',
     [req_host_target_ghc, only_ways(['normal']),
      extra_files(['stable_names/Names.hs', 'stable_names/Client.hs', 'stable_names/run.sh'])],
     makefile_test, ['DepStableNames'])

# See recomp_rule_modules/run.sh.
test('DepRecompRuleModules',
     [req_host_target_ghc, only_ways(['normal']),
      extra_files(['recomp_rule_modules/run.sh'])],
     makefile_test, ['DepRecompRuleModules'])

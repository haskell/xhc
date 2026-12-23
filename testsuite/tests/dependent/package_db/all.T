test('DepInstalledBootIfaceDb',
     [req_host_target_ghc, req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['installed_boot_db', '../should_run/OpenMapWorker.hs',
                   '../should_run/InstalledNotSource.hs',
                   '../should_run/InstalledNotProof.hs',
                   '../should_run/PreludePairExport.hs',
                   '../should_run/NativeOpenInstalledPair.hs',
                   '../should_run/NativeOpenInstalledPair.stdout',
                   '../should_run/InstalledStagedPair.hs',
                   '../should_run/WrongRigidPair.hs',
                   '../should_run/WrongGroundPair.hs',
                   '../should_run/WrongPairNamespace.hs',
                   '../should_run/WrongPairRule.hs'])],
     makefile_test, ['DepInstalledBootIfaceDb'])

test('DepHoleFitsPackageDb',
     [req_host_target_ghc, req_interp, only_ways(['normal']),
      extra_files(['package_hole_fits'])],
     makefile_test, ['DepHoleFitsPackageDb'])

test('DepInstalledProofRecomp',
     [req_host_target_ghc, only_ways(['normal']), extra_files(['installed_proof'])],
     makefile_test, ['DepInstalledProofRecomp'])

test('DepInstalledProofIncremental',
     [req_host_target_ghc, unless(ghc_dynamic(), skip), only_ways(['normal']),
      extra_files(['installed_proof'])],
     makefile_test, ['DepInstalledProofIncremental'])

test('DepInstalledProofPatSyn',
     [req_host_target_ghc, only_ways(['normal'])],
     makefile_test, ['DepInstalledProofPatSyn'])

test('DepInstalledProofClosedEval',
     [req_host_target_ghc, req_interp, req_rts_linker,
      unless(ghc_dynamic(), skip), when(opsys('mingw32'), skip),
      only_ways(['normal'])],
     makefile_test, ['DepInstalledProofClosedEval'])

test('DepPackageFacadeDb',
     [req_host_target_ghc, only_ways(['normal']),
      extra_files(['package_facade_db', '../should_run/PackedVecLibrary.hs',
                   '../should_run/RetainedCharVector.hs',
                   '../should_run/RetainedCharLength.hs',
                   '../should_run/RetainedCharProjection.hs'])],
     makefile_test, ['DepPackageFacadeDb'])

# Each case replaces an installed provider under the same unit ID and checks
# which clients accept an old proof. See definition_hashes/run.sh.
def definition_hash_test(name, case, *setup):
    test(name,
         [req_host_target_ghc, only_ways(['normal']),
          extra_files(['definition_hashes/run.sh']), *setup],
         makefile_test, ['DepDefinitionHash CASE=' + case])

# The change is unrelated to the proof. Today a proof records the full interface
# hash of the provider, so GHC rejects it.
definition_hash_test('DepDefinitionHashUnrelatedBody', 'unrelated-body', expect_fail)
definition_hash_test('DepDefinitionHashUnrelatedHelper', 'unrelated-helper', expect_fail)
definition_hash_test('DepDefinitionHashUnrelatedAdded', 'unrelated-added', expect_fail)

# The proof uses what changed.
definition_hash_test('DepDefinitionHashBody', 'body')
definition_hash_test('DepDefinitionHashPrivateHelper', 'private-helper')
definition_hash_test('DepDefinitionHashHelper', 'helper')
definition_hash_test('DepDefinitionHashCallee', 'callee')
definition_hash_test('DepDefinitionHashAlias', 'alias')
definition_hash_test('DepDefinitionHashRecursiveSwap', 'recursive-swap')
definition_hash_test('DepDefinitionHashOpaqueSwap', 'opaque-swap')
definition_hash_test('DepDefinitionHashMethod', 'method')

# The proof uses a fact that an addition changes.
definition_hash_test('DepDefinitionHashRule', 'rule')
definition_hash_test('DepDefinitionHashHelperRule', 'helper-rule')
definition_hash_test('DepDefinitionHashOrphanRule', 'orphan-rule')
definition_hash_test('DepDefinitionHashPublish', 'publish')
definition_hash_test('DepDefinitionHashWithhold', 'withhold')
definition_hash_test('DepDefinitionHashAppears', 'appears')
definition_hash_test('DepDefinitionHashInstanceAdded', 'instance-added')

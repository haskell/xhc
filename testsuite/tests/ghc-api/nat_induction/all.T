test('NatInductionCertificate',
     [req_host_target_ghc, only_ways(['normal']),
      extra_run_opts(f'"{config.libdir}" NatProducer.hs'),
      extra_files(['NatCertificate.hs', 'NatProducer.hs'])],
     multimod_compile_and_run, ['NatInductionCertificate', '-package ghc'])

test('NativeNatTransportEntry',
     [req_host_target_ghc, unless(have_ncg(), skip), only_ways(['normal']),
      extra_run_opts(f'"{config.libdir}"'),
      extra_files(['NativeNatSchema.hs', 'NativeNatTransportDecl.hs',
                   'NativeNatTransportDecl.hs-boot', 'NativeNatTransportGraph.hs'])],
     compile_and_run, ['-package ghc'])

test('NatNativeInterface',
     [req_host_target_ghc, req_process, unless(opsys('linux') and have_ncg(), skip),
      only_ways(['normal']),
      extra_files(['NatNativeInterface.sh', 'NatNativeModule.hs',
                   'NativeNatSchema.hs', 'NativeNatProvider.hs-boot',
                   '../../../../docs/dependent-haskell/examples/native-nat-transport/NatTransportFromSource.hs',
                   'NatNativeDemand.hs', 'NatNativeRebind.hs', 'NatNativeModeClient.hs'])],
     run_command,
     [f'"{config.compiler}" --make -v0 -package ghc NatNativeModule.hs -o producer '
      f'&& bash NatNativeInterface.sh "{config.compiler}" "{config.ghc_pkg}" "{config.libdir}" ./producer'])

nat_example = '../../../../docs/dependent-haskell/examples/native-nat-transport/'
test('NatRetainedSourceProof',
     [req_host_target_ghc, req_process, unless(opsys('linux') and have_ncg(), skip),
      only_ways(['normal']),
      extra_files([nat_example + file for file in
                   ['NatTransportFromSource.hs', 'RetainedProof.hs',
                    'Rows.hs', 'retag-declaration.hs-boot', 'RowClient.hs', 'WholeTransport.hs',
                    'FiberTransport.hs', 'FiberClient.hs',
                    'run-example.sh']])],
     run_command,
     [f'"{config.compiler}" --make -v0 -package ghc -main-is NatTransportFromSource '
      f'NatTransportFromSource.hs -o producer && bash run-example.sh "{config.compiler}" '
      f'"{config.ghc_pkg}" "{config.libdir}" ./producer'])

test('NatNativeDriver',
     [req_host_target_ghc, req_process, unless(opsys('linux') and have_ncg(), skip),
      only_ways(['normal']),
      extra_files(['NatNativeDriver.sh', 'NativeNatSchema.hs',
                   'NatNativeDoubleTransport.hs', 'NatNativeDoubleClient.hs',
                   'NatNativeBoxedTheorem.hs', 'NatNativeBoxedClient.hs',
                   'NatNativeBoxedList.hs', 'NatNativeBoxedListClient.hs',
                   'NatNativeBoxedAssoc.hs', 'NatNativeBoxedAssocClient.hs', 'NatNativeSuccRight.hs',
                   'NatNativeOrdinaryHelper.hs', 'NatNativeOrdinaryHelperClient.hs',
                   'NatNativeListTransport.hs', 'NatNativeListClient.hs',
                   'NatNativeAssocTransport.hs', 'NatNativeAssocClient.hs',
                   'NatNativeCallbackProvider.hs', 'NatNativeCallbackClient.hs'] +
                  [nat_example + file for file in ['Rows.hs', 'WholeTransport.hs', 'RowClient.hs',
                                                   'FiberTransport.hs', 'FiberClient.hs']])],
     run_command,
     [f'bash NatNativeDriver.sh "{config.compiler}" "{config.libdir}"'])

test('NatNativeRetained',
     [req_host_target_ghc, req_process, unless(opsys('linux') and have_ncg(), skip),
      only_ways(['normal']),
      extra_files(['NatNativeRetained.sh', 'NatNativeRetainedClient.hs',
                   nat_example + 'Rows.hs', nat_example + 'WholeTransport.hs'])],
     run_command,
     [f'bash NatNativeRetained.sh "{config.compiler}" "{config.ghc_pkg}" "{config.libdir}"'])

test('TreeInduction',
     [req_host_target_ghc, req_process, unless(opsys('linux') and have_ncg(), skip),
      only_ways(['normal']),
      extra_files(['TreeInduction.sh', 'InductionTree.hs', 'TreeMirrorSize.hs',
                   'TreeMirrorTwice.hs', 'TreeProofClient.hs'])],
     run_command, ['bash TreeInduction.sh "{compiler}" "{libdir}"'])

test('StructuralInductionLint',
     [req_host_target_ghc, only_ways(['normal']),
      extra_run_opts(f'"{config.libdir}"'),
      extra_files(['StructuralInductionLintFixture.hs'])],
     compile_and_run, ['-package ghc'])

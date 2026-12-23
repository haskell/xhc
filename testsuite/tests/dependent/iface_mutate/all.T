test('DepIfaceBinaryMutate',
     [req_process, req_host_target_ghc, req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['../should_run/NativeDepFunCoProvider.hs',
                   '../should_run/NativeDepFunCoMutate.hs',
                   '../should_run/NativeDepFunCoClient.hs',
                   '../should_run/NativeDepFunCoWire.hs'])],
     makefile_test, ['DepIfaceBinaryMutate'])

test('DepIfaceGadtFieldsMutate',
     [req_process, req_host_target_ghc, req_interp, req_rts_linker, only_ways(['normal']),
      extra_files(['iface_binary_mutate', '../should_run/PackedVecLibrary.hs',
                   '../should_run/NativeNonuniformGadtFieldsProvider.hs',
                   '../should_run/NativeLegacyGadtFieldsMutate.hs'])],
     makefile_test, ['DepIfaceGadtFieldsMutate'])

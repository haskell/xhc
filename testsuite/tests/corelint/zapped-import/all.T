test('ZappedImportLint',
     [req_host_target_ghc, only_ways(['normal']), extra_files(['ZapProvider.hs'])],
     makefile_test, ['ZappedImportLint'])

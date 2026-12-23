test('GAcoDTsImported',
     [extra_files(['Provider.hs', 'Facade.hs', 'Direct.hs', 'Qualified.hs'])],
     multimod_compile_and_run, ['GAcoDTsImported', '-Werror=unused-imports'])
test('GAcoDTsImportedReadOnly',
     [extra_files(['Provider.hs']),
      grep_errmsg(r'(An imported copattern requires the named constructor)', [1])],
     multimod_compile_fail, ['GAcoDTsImportedReadOnly', '-v0'])
test('GAcoDTsImportedLookalike',
     [extra_files(['Provider.hs', 'Lookalike.hs']),
      grep_errmsg(r'(.hd. is not a codata observation with a named constructor\.)', [1])],
     multimod_compile_fail, ['GAcoDTsImportedLookalike', '-v0'])

test('GAcoDTsImportedSplit',
     [extra_files(['Provider.hs', 'Storage.hs', 'Observers.hs', 'SplitClient.hs'])],
     multimod_compile_and_run,
     ['GAcoDTsImportedSplit', '-XHaskell2010 -XStrictData -XNoLazyFieldAnnotations -Werror=unused-imports'])
test('GAcoDTsImportedMixedOwner',
     [extra_files(['Provider.hs', 'Storage.hs', 'Observers.hs']),
      grep_errmsg(r"(GAcoDTsImportedMixedOwner\.hs:13:1:(?: error:)? \[GHC-67213\]|Copatterns for a producer must use observations of the same codata type\.|\$GAcoDT:[\w']+|\$copattern[0-9]+)", [1])],
     multimod_compile_fail, ['GAcoDTsImportedMixedOwner', '-v0 -XHaskell2010'])
test('GAcoDTsImportedStageUsage',
     [extra_files(['Provider.hs', 'Facade.hs']),
      grep_errmsg(r"(GAcoDTsImportedStageUsage\.hs:[0-9]+:1:)(?: warning:)? (\[GHC-66111\])", [1, 2])],
     multimod_compile, ['GAcoDTsImportedStageUsage', '-v0 -Wunused-imports'])

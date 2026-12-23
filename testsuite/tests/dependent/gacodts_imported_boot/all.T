
test('GAcoDTsImportedWarmBoot',
     [extra_files(['BootProvider.hs', 'BootProvider.hs-boot', 'BootWitness.hs']),
      grep_errmsg(r"(GAcoDTsImportedWarmBoot\.hs:9:1:(?: error:)? \[GHC-67213\]|A SOURCE import cannot authorize an imported copattern: .hd.|\$GAcoDT:[\w']+|\$copattern[0-9]+)", [1])],
     multimod_compile_fail, ['GAcoDTsImportedWarmBoot', '-v0 -j1'])

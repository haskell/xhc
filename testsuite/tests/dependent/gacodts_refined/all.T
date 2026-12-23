test('GAcoDTsRefined',
     [only_ways(['normal']),
      extra_files(['GAcoDTsRefined.sh', 'RefinedMain.hs',
                   'RefinedSurfaceProvider.hs', 'RefinedSurfaceClient.hs',
                   'RefinedSurfaceCoerce.hs', 'RefinedSurfaceNoRankN.hs',
                   'RefinedSurfaceWrongIndex.hs', 'OrdinaryRankNReject.hs'])],
     run_command, ['bash GAcoDTsRefined.sh "{compiler}" "{libdir}"'])

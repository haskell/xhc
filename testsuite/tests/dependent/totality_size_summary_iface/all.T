test('TotalitySizeSummaryIface',
     [only_ways(['normal']),
      extra_files(['check.sh', 'SizeSummaryProvider.hs', 'SizeSummaryClient.hs'])],
     makefile_test, ['TotalitySizeSummaryIface'])

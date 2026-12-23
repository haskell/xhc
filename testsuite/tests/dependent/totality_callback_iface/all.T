test('NativeTotalityCallbackIface',
     [only_ways(['normal']),
      extra_files(['check.sh', 'CallbackProvider.hs', 'CurriedClient.hs',
                   'RefedClient.hs', 'VisitProvider.hs', 'VisitClient.hs',
                   'ParametricClient.hs'])],
     makefile_test, ['NativeTotalityCallbackIface'])

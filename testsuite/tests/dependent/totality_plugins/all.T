test('TotalityPluginSuite',
     [req_plugins, req_rts_linker, only_ways(['normal']),
      extra_files(['TotalityPlugin.hs', 'TotalityPluginSecond.hs',
                   'TotalityPluginProv.hs', 'TotalityPluginClient.hs',
                   'TotalityPluginBottom.hs',
                   'TotalityPluginRefute.hs', 'TotalityPluginEmptyProv.hs',
                   'run.sh'])],
     makefile_test, ['TotalityPluginSuite'])

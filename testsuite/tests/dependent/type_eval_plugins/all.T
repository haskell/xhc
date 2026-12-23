test('TypeEvalPluginCase',
     [req_plugins, req_rts_linker, only_ways(['normal']),
      extra_files(['EvalPlugin.hs', 'EvalPluginCase.hs', 'EvalPluginEmpty.hs',
                   'EvalPluginFamilies.hs', 'EvalPluginIsolated.hs',
                   'EvalPluginMain.hs', 'EvalPluginNative.hs',
                   'EvalPluginZappedInput.hs', 'run.sh'])],
     makefile_test, ['TypeEvalPluginCase'])

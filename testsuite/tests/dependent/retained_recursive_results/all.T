test('RetainedRecursiveResults',
     [only_ways(['normal']),
      extra_files(['check.sh', 'RepeatProvider.hs', 'RepeatProof.hs',
                   'RepeatWrongOrder.hs', 'RepeatLoop.hs', 'RepeatRun.hs',
                   'RepeatLocal.hs', 'RepeatHiddenProvider.hs',
                   'RepeatHiddenProof.hs'])],
     run_command, ['bash check.sh "{compiler}" "{libdir}"'])

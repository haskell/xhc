test('EtaForgetGiven',
     [only_ways(['normal']),
      extra_files(['check.sh', 'Provider.hs', 'Other.hs', 'Client.hs'])],
     run_command, ['bash check.sh "{compiler}" "{libdir}"'])

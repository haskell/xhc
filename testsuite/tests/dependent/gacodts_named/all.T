test('GAcoDTsNamed',
     [only_ways(['normal']),
      extra_files(['GAcoDTsNamed.sh', 'NamedProvider.hs', 'NamedClient.hs',
                   'NamedObserverEquations.hs',
                   'NamedWalk.hs', 'NamedWrongOrder.hs', 'NamedWrongType.hs',
                   'NamedExtra.hs', 'NamedAmbiguous.hs'])],
     run_command, ['bash GAcoDTsNamed.sh "{compiler}" "{libdir}"'])

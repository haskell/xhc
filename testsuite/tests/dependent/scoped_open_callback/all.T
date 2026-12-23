test('ScopedOpenCallback',
     [only_ways(['normal']), extra_files(['check.sh', 'Provider.hs', 'Main.hs'])],
     run_command, ['bash check.sh "{compiler}" "{libdir}"'])

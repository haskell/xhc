test('ScopedLogicalFunext',
     [only_ways(['normal']), extra_files(['ScopedLogicalFunext.sh', 'fixtures/'])],
     run_command, ['bash ScopedLogicalFunext.sh "{compiler}" "{libdir}" direct'])

# Require the same result when the local induction uses named endpoint aliases.
test('ScopedLogicalFunextAlias',
     [only_ways(['normal']), extra_files(['ScopedLogicalFunext.sh', 'fixtures/'])],
     run_command, ['bash ScopedLogicalFunext.sh "{compiler}" "{libdir}" alias'])

test('ScopedLogicalFunextInline',
     [only_ways(['normal']), extra_files(['ScopedLogicalFunext.sh', 'fixtures/'])],
     run_command, ['bash ScopedLogicalFunext.sh "{compiler}" "{libdir}" inline'])

test('ScopedLogicalFunextBool',
     [only_ways(['normal']), extra_files(['ScopedLogicalFunextBool.sh', 'fixtures/'])],
     run_command, ['bash ScopedLogicalFunextBool.sh "{compiler}" "{libdir}"'])

test('LogicalApiLifecycle',
     [req_host_target_ghc, only_ways(['normal']), ignore_stderr, extra_files(['fixtures/']),
      extra_run_opts(f'"{config.libdir}"')],
     compile_and_run, ['-package ghc -package exceptions'])

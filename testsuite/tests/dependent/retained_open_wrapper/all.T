test('RetainedOpenWrapper', only_ways(['normal']), compile,
     ['-XGHC2024 -O0 -dcore-lint -dstg-lint'])
test('RetainedOpenWrapperOpt',
     [only_ways(['normal']), extra_files(['RetainedOpenWrapper.hs'])],
     multimod_compile, ['RetainedOpenWrapper', '-XGHC2024 -O2 -v0 -dcore-lint -dstg-lint'])
test('RetainedOpenWrapperInline', only_ways(['normal']), compile,
     ['-XGHC2024 -O0 -dcore-lint -dstg-lint'])
test('RetainedOpenWrapperWrongDomain',
     grep_errmsg(r'(RetainedOpenWrapperWrongDomain\.hs:\d+:\d+: \[GHC-18872\]|Couldn.t match kind)', [1]),
     compile_fail, ['-XGHC2024'])
test('RetainedOpenWrapperWrongFamily',
     grep_errmsg(r'(RetainedOpenWrapperWrongFamily\.hs:\d+:\d+: \[GHC-83865\]|Couldn.t match type)', [1]),
     compile_fail, ['-XGHC2024'])

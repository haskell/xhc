test('GAcoDTsLocalObservationType',
     grep_errmsg(r'(GAcoDTsLocalObservationType\.hs:4:\d+: \[GHC-67213\]|Type declarations inside a codata observation block are not supported\.|Use a top-level type synonym\.)', [1]),
     compile_fail, [''])
test('GAcoDTsOuterObservationType', normal, compile, [''])

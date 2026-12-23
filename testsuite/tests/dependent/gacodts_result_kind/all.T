test('GAcoDTsRefinedUnlifted',
     grep_errmsg(r'(GAcoDTsRefinedUnlifted\.hs:6:\d+: \[GHC-67213\]|A codata observation must return a lifted type\.)', [1]),
     compile_fail, [''])
test('GAcoDTsRigidUnlifted',
     grep_errmsg(r'(GAcoDTsRigidUnlifted\.hs:6:\d+: \[GHC-67213\]|A codata observation must return a lifted type\.)', [1]),
     compile_fail, [''])
test('GAcoDTsShadowedUnlifted',
     grep_errmsg(r'(GAcoDTsShadowedUnlifted\.hs:6:\d+: \[GHC-67213\]|A codata observation must return a lifted type\.)', [1]),
     compile_fail, [''])
test('GAcoDTsLiftedObservationResults', normal, compile,
     ['-O2 -dcore-lint -dstg-lint'])

test('NativeScopedBinary',
     [only_ways(['normal']),
      extra_files(['NativeScopedBinaryProvider.hs', 'NativeScopedBinaryWrong.hs'])],
     makefile_test, ['NativeScopedBinary'])

test('NativeScopedHigher',
     [only_ways(['normal']), extra_files(['NativeScopedBinaryProvider.hs', 'NativeScopedHigherProvider.hs'])],
     makefile_test, ['NativeScopedHigher'])

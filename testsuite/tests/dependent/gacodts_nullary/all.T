test('GAcoDTsNullary',
     [only_ways(['normal']),
      extra_files(['GAcoDTsNullary.sh', 'NullaryProvider.hs', 'NullaryClient.hs',
                   'NullaryOrdinary.hs', 'NullaryMixed.hs', 'NullaryMissing.hs',
                   'NullaryDuplicate.hs', 'NullaryParenthesized.hs',
                   'NullaryWrongType.hs', 'NullaryUnsigned.hs'])],
     run_command, ['bash GAcoDTsNullary.sh "{compiler}" "{libdir}"'])

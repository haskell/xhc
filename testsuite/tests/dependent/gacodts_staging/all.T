test('GAcoDTsStaging',
     [only_ways(['normal']), req_th, req_interp, req_rts_linker,
      extra_files(['GAcoDTsStaging.sh'])],
     run_command, ['bash GAcoDTsStaging.sh "{compiler}" "{libdir}" ' + config.ghc_th_way_flags])

test('SpecializedRetainedWitnessProjection',
     [only_ways(['normal']),
      extra_files(['check.sh', 'SigmaBasis.hs', 'PacketWitness.hs', 'PacketControls.hs',
                   'PacketNamed.hs', 'PacketRuled.hs', 'PacketWired.hs', 'PacketWrong.hs',
                   'PacketOther.hs', 'ParcelLocal.hs',
                   'Main.hs'])],
     run_command, ['bash check.sh "{compiler}" "{libdir}"'])

test('SpecializedRetainedWitnessOrphan',
     [only_ways(['normal']), extra_files(['orphan'])],
     run_command, ['bash orphan/check.sh "{compiler}" "{libdir}"'])

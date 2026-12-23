TOP=../../..
include $(TOP)/mk/boilerplate.mk
include $(TOP)/mk/test.mk
SHELL = /bin/bash

HC_BASE = '$(TEST_HC)' $(TEST_HC_OPTS) -package-env -

.PHONY: DepRecompHomeRules DepRecompScopedDictionary DepRecompTypeLambda \
        DepRecompSourceUpgrade DepRecompMapRules DepRecompLocalOpen \
        DepRecompImplicitExistential DepRecompClosedEval \
        DepRecompClosedProjection DepRecompClosedNested DepRecompClosedSum \
        DepRecompClosedOptimised DepRecompBodyUses DepDefinitionStamps \
        DepRecompRuleFlag DepRecompRuleModules

# A type that uses a function of a boot file.
.PHONY: DepRecompBootFunction
DepRecompBootFunction:
	@HC='$(TEST_HC)' HC_OPTS='$(TEST_HC_OPTS) $(ghcThWayFlags) -package-env -' ./run.sh

# The same modules, compiled with other uniques.
.PHONY: DepStableNames
DepStableNames:
	@HC='$(TEST_HC)' HC_OPTS='$(TEST_HC_OPTS) $(ghcThWayFlags) -package-env - -v0 -fwrite-totality' ./run.sh

# 1a. Home-rule interface-hash invalidation.
DepRecompHomeRules:
	@set -euo pipefail; \
	for mode in code nocode; do \
	  mkdir -p "hr_$$mode"; \
	  cp recomp_home_rules/FoldProvider.hs recomp_home_rules/RuleHelper.hs \
	     recomp_home_rules/RuleBridge.hs recomp_home_rules/SafeConsumer.hs \
	     recomp_home_rules/RuleProof.hs "hr_$$mode/"; \
	  ( cd "hr_$$mode"; \
	    flags="-no-link"; \
	    if [ "$$mode" = nocode ]; then flags="-fno-code -fwrite-interface"; fi; \
	    $(HC_BASE) -O2 -v1 --make $$flags RuleProof.hs SafeConsumer.hs > initial.log 2>&1; \
	    $(HC_BASE) -O2 -v1 --make $$flags RuleProof.hs SafeConsumer.hs > noop.log 2>&1; \
	    if grep -Fq 'Compiling ' noop.log; then cat noop.log; exit 1; fi; \
	    cp SafeConsumer.hi safe-before.hi; \
	    sed 's/NOINLINE private/INLINE private/' RuleHelper.hs > RuleHelper.tmp && mv RuleHelper.tmp RuleHelper.hs; \
	    $(HC_BASE) -O2 -v1 --make $$flags RuleProof.hs SafeConsumer.hs > changed.log 2>&1; \
	    grep -Eq 'Compiling RuleHelper .*Source file changed' changed.log; \
	    grep -Eq 'Compiling RuleProof .*RuleHelper changed \(raw\)' changed.log; \
	    if grep -Eq 'Compiling (RuleBridge|SafeConsumer|FoldProvider)' changed.log; then cat changed.log; exit 1; fi; \
	    cmp -s safe-before.hi SafeConsumer.hi; \
	    if [ "$$mode" = code ]; then \
	      printf '\n{-# RULES "late/home-fold-empty" [0] fold lateStep False [] = True #-}\n' >> RuleHelper.hs; \
	      if $(HC_BASE) -O2 -v1 --make $$flags RuleProof.hs SafeConsumer.hs > rule.log 2>&1; then cat rule.log; exit 1; fi; \
	      grep -Eq 'RuleProof.hs:.*error: \[GHC-83605\]' rule.log; \
	    fi ); \
	done

# 1b. Scoped dictionary Core reload.
DepRecompScopedDictionary:
	@set -euo pipefail; \
	mkdir -p sd_prov sd_cli sd_inc sd_bc_prov sd_bc_cli sd_reify; \
	cp recomp_home_rules/Provider.hs sd_prov/; \
	( cd sd_prov && $(HC_BASE) $(ghcThWayFlags) -v0 -O2 -DSCOPED_DICTIONARY_EXPORT -fwrite-if-simplified-core -c Provider.hs ); \
	cp sd_prov/Provider.hi recomp_home_rules/CompileTime.hs recomp_home_rules/ScopedMain.hs sd_cli/; \
	( cd sd_cli && \
	  $(HC_BASE) $(ghcThWayFlags) -v0 -fprefer-byte-code -fignore-interface-pragmas -c CompileTime.hs && \
	  $(HC_BASE) $(ghcThWayFlags) -v0 -c ScopedMain.hs && \
	  $(HC_BASE) $(ghcThWayFlags) -v0 ScopedMain.o CompileTime.o -o run && \
	  test "$$(./run)" = '((True,False),(False,True),(True,()))' ); \
	cp sd_prov/Provider.hi recomp_home_rules/ScopedReify.hs sd_reify/; \
	( cd sd_reify && $(HC_BASE) $(ghcThWayFlags) -v0 -fno-code -c ScopedReify.hs ); \
	cp recomp_home_rules/Provider.hs recomp_home_rules/CompileTime.hs recomp_home_rules/ScopedMain.hs sd_inc/; \
	( cd sd_inc && \
	  printf ':main\n:quit\n' | '$(TEST_HC)' $(TEST_HC_OPTS_INTERACTIVE) -package-env - -fbyte-code -fwrite-if-simplified-core -fprefer-byte-code -DSCOPED_DICTIONARY_EXPORT -v3 -ddump-if-trace ScopedMain.hs > first.log 2>&1 && \
	  grep -Fq '((True,False),(False,True),(True,()))' first.log && \
	  sed 's/opposite True, opposite False/opposite False, opposite True/' CompileTime.hs > CompileTime.tmp && mv CompileTime.tmp CompileTime.hs && \
	  printf ':main\n:quit\n' | '$(TEST_HC)' $(TEST_HC_OPTS_INTERACTIVE) -package-env - -fbyte-code -fwrite-if-simplified-core -fprefer-byte-code -DSCOPED_DICTIONARY_EXPORT -v3 -ddump-if-trace ScopedMain.hs > second.log 2>&1 && \
	  grep -Eq 'Skipping +Provider' second.log && \
	  grep -Fq 'Generating ByteCode for Provider' second.log && \
	  grep -Fq '((False,True),(True,False),(True,()))' second.log ); \
	cp recomp_home_rules/Provider.hs sd_bc_prov/; \
	( cd sd_bc_prov && $(HC_BASE) $(ghcThWayFlags) -v0 -DSCOPED_DICTIONARY_EXPORT -fbyte-code -fwrite-byte-code -fwrite-interface -c Provider.hs ); \
	cp sd_bc_prov/Provider.hi sd_bc_prov/Provider.gbc recomp_home_rules/CompileTime.hs recomp_home_rules/ScopedMain.hs sd_bc_cli/; \
	( cd sd_bc_cli && \
	  $(HC_BASE) $(ghcThWayFlags) -v0 -fprefer-byte-code -c CompileTime.hs && \
	  $(HC_BASE) $(ghcThWayFlags) -v0 -c ScopedMain.hs && \
	  $(HC_BASE) $(ghcThWayFlags) -v0 ScopedMain.o CompileTime.o -o run && \
	  test "$$(./run)" = '((True,False),(False,True),(True,()))' )

# 1c. Type-lambda hidden family and record-selector recompilation.
DepRecompTypeLambda:
	@set -euo pipefail; \
	mkdir -p tl_recomp; \
	cp TypeLambda.hs NativeTypeLambdaScope.hs SchemaColumns.hs tl_recomp/; \
	cp recomp_home_rules/TypeLambdaOrdinary.hs tl_recomp/Ordinary.hs; \
	( cd tl_recomp && \
	  $(HC_BASE) -v0 -fomit-interface-pragmas --make -no-link Ordinary.hs && \
	  $(HC_BASE) -v1 -fomit-interface-pragmas --make -no-link Ordinary.hs > warm.log 2>&1 && \
	  ! grep -Fq 'Compiling ' warm.log && \
	  sed 's/ -> Either a b)/ -> Either b a)/' ../TypeLambda.hs > TypeLambda.hs && \
	  ! $(HC_BASE) -v1 -fomit-interface-pragmas --make -no-link Ordinary.hs > changed.log 2>&1 && \
	  grep -Fq 'Compiling Ordinary' changed.log && \
	  cp ../TypeLambda.hs TypeLambda.hs && \
	  $(HC_BASE) -v0 -fomit-interface-pragmas --make -no-link Ordinary.hs && \
	  sed '/{ checkedCells ::/s/Either e a/Either a e/' ../TypeLambda.hs > TypeLambda.hs && \
	  ! $(HC_BASE) -v1 -fomit-interface-pragmas --make -no-link Ordinary.hs > field.log 2>&1 && \
	  grep -Fq '[GHC-25897]' field.log )

# 2a. Character-case source-equation and rule interface upgrades across
#     separate compilation and --make.
DepRecompSourceUpgrade:
	@set -euo pipefail; \
	mkdir -p ch_prov ch_exp ch_cli ch_fwd ch_rules; \
	cp CharacterCase.hs ch_prov/; \
	cp recomp_source_upgrade/CharForward.hs ch_exp/Forward.hs; \
	cp recomp_source_upgrade/CharAliasExport.hs ch_exp/AliasExport.hs; \
	cp CharacterExport.hs ch_exp/; \
	cp NativeOpenCharFamily.hs ch_cli/; \
	cp recomp_source_upgrade/CharProof.hs ch_cli/Proof.hs; \
	( cd ch_prov && $(HC_BASE) -v0 -O0 -fomit-interface-pragmas -fno-write-if-simplified-core -c CharacterCase.hs ); \
	cp ch_prov/CharacterCase.hi ch_exp/; \
	( cd ch_exp && $(HC_BASE) -v0 -O0 -i -i. -fomit-interface-pragmas -fno-write-if-simplified-core -c Forward.hs CharacterExport.hs AliasExport.hs ); \
	cp ch_exp/*.hi ch_cli/; \
	( cd ch_cli && \
	  $(HC_BASE) -v0 -O0 -i -i. -c NativeOpenCharFamily.hs Proof.hs && \
	  $(HC_BASE) -v0 -O0 NativeOpenCharFamily.o ../ch_exp/CharacterExport.o ../ch_prov/CharacterCase.o -o run && \
	  test "$$(./run)" = '[88,201,33]' && \
	  $(HC_BASE) -v1 -O0 -i -i. -c NativeOpenCharFamily.hs > reuse.log 2>&1 && \
	  grep -Fxq 'compilation IS NOT required' reuse.log ); \
	sed -e "s/upper 'x' = 'X'/upper 'x' = 'Y'/" -e "s/flag 'x' = True/flag 'x' = False/" CharacterCase.hs > ch_prov/CharacterCase.hs; \
	( cd ch_prov && $(HC_BASE) -v0 -O0 -fforce-recomp -fomit-interface-pragmas -fno-write-if-simplified-core -c CharacterCase.hs ); \
	cp ch_prov/CharacterCase.hi ch_cli/; \
	( cd ch_cli && ! $(HC_BASE) -v0 -O0 -i -i. -fomit-interface-pragmas -fno-write-if-simplified-core -c Proof.hs > stale.log 2>&1 && { grep -Fq '[GHC-94237]' stale.log || { cat stale.log >&2; exit 1; }; } ); \
	cp ch_prov/CharacterCase.hi ch_exp/; \
	( cd ch_exp && $(HC_BASE) -v0 -O0 -i -i. -fomit-interface-pragmas -fno-write-if-simplified-core -c Forward.hs CharacterExport.hs AliasExport.hs ); \
	cp ch_exp/*.hi ch_cli/; \
	( cd ch_cli && ! $(HC_BASE) -v0 -O0 -i -i. -fomit-interface-pragmas -fno-write-if-simplified-core -c Proof.hs > changed.log 2>&1 && { grep -Fq '[GHC-83865]' changed.log || { cat changed.log >&2; exit 1; }; } ); \
	cp CharacterCase.hs NativeOpenCharFamily.hs ch_fwd/; \
	cp recomp_source_upgrade/CharForward.hs ch_fwd/Forward.hs; \
	sed -e 's/import qualified CharacterCase/import qualified Forward/' -e 's/CharacterCase.upper/Forward.convert/' CharacterExport.hs > ch_fwd/CharacterExport.hs; \
	( cd ch_fwd && \
	  $(HC_BASE) -v0 -O0 -i -i. --make NativeOpenCharFamily.hs -o run && \
	  test "$$(./run)" = '[88,201,33]' && \
	  sed "s/upper 'x' = 'X'/upper 'x' = 'Y'/" ../CharacterCase.hs > CharacterCase.hs && \
	  $(HC_BASE) -v0 -O0 -i -i. --make NativeOpenCharFamily.hs -o run && \
	  test "$$(./run)" = '[89,201,33]' ); \
	cp CharacterCase.hs CharacterExport.hs ch_rules/; \
	printf '\n{-# NOINLINE upper #-}\n' >> ch_rules/CharacterCase.hs; \
	cp recomp_source_upgrade/CharOrphan.hs ch_rules/Orphan.hs; \
	sed '/^import CharacterExport/a import Orphan ()' NativeOpenCharFamily.hs > ch_rules/Client.hs; \
	( cd ch_rules && ! $(HC_BASE) -v0 -O1 -i -i. -fno-omit-interface-pragmas -fno-ignore-interface-pragmas --make Client.hs -o stale > invalid.log 2>&1 && grep -Fq '[GHC-83605]' invalid.log )

# 2b. Prelude map source-equation and rewrite-rule interface upgrades.
DepRecompMapRules:
	@set -euo pipefail; \
	mkdir -p mp_recomp mp_cons mp_cons_cli mp_comp mp_comp_cli; \
	cp PreludeMapLengthSource.hs recomp_source_upgrade/CountOne.hs mp_recomp/; \
	cp PreludeMapLengthSize.hs mp_recomp/PreludeMapLengthSize.hs; \
	( cd mp_recomp && \
	  $(HC_BASE) -v0 -O1 -fomit-interface-pragmas -fno-code -fwrite-interface --make CountOne.hs && \
	  sed 's/= Succ (size xs)$$/= Succ (Succ (size xs))/' ../PreludeMapLengthSize.hs > PreludeMapLengthSize.hs && \
	  ! $(HC_BASE) -v0 -O1 -fomit-interface-pragmas -fno-code -fwrite-interface --make CountOne.hs > changed.log 2>&1 && \
	  grep -Fq '[GHC-83865]' changed.log && \
	  sed -e '1s/DependentTypes, ListTuplePuns/DataKinds, NoDependentTypes, TypeOperators/' -e '3s/ (\.\.)//g' -e '/^{-# OPTIONS_GHC -fwrite-source-equations #-}/d' ../PreludeMapLengthSize.hs > PreludeMapLengthSize.hs && \
	  ! $(HC_BASE) -v0 -O1 -fomit-interface-pragmas -fno-code -fwrite-interface --make CountOne.hs > withdrawn.log 2>&1 && \
	  grep -Fq '[GHC-83865]' withdrawn.log && \
	  cp ../PreludeMapLengthSize.hs PreludeMapLengthSize.hs && \
	  $(HC_BASE) -v0 -O1 -fomit-interface-pragmas -fno-code -fwrite-interface --make CountOne.hs ); \
	cp NativeOpenInstalledMapProducer.hs PreludeMapSource.hs mp_cons/; \
	sed 's/import qualified Prelude as P/import qualified NativeOpenInstalledMapProducer as W\nimport qualified Prelude as P/; s/P\.map/W.mapper/g' PreludeMapSource.hs > mp_cons/PreludeMapSource.hs; \
	( cd mp_cons && $(HC_BASE) -v0 -O1 -fenable-rewrite-rules -DCONS_RULE -c NativeOpenInstalledMapProducer.hs PreludeMapSource.hs ); \
	cp mp_cons/*.hi recomp_source_upgrade/ConsProof.hs mp_cons_cli/; \
	( cd mp_cons_cli && $(HC_BASE) -v0 -O1 -i -i. -fenable-rewrite-rules -c ConsProof.hs ); \
	( cd mp_cons && $(HC_BASE) -v0 -O1 -fenable-rewrite-rules -DCONS_RULE -DFORCE_HEAD -fforce-recomp -c NativeOpenInstalledMapProducer.hs ); \
	cp mp_cons/NativeOpenInstalledMapProducer.hi mp_cons_cli/; \
	( cd mp_cons_cli && ! $(HC_BASE) -v0 -O1 -i -i. -fenable-rewrite-rules -c ConsProof.hs > stale.log 2>&1 && { grep -Fq '[GHC-94237]' stale.log || { cat stale.log >&2; exit 1; }; } ); \
	( cd mp_cons && $(HC_BASE) -v0 -O1 -fenable-rewrite-rules -DCONS_RULE -DFORCE_HEAD -c PreludeMapSource.hs ); \
	cp mp_cons/*.hi mp_cons_cli/; \
	( cd mp_cons_cli && ! $(HC_BASE) -v0 -O1 -i -i. -fenable-rewrite-rules -c ConsProof.hs > changed.log 2>&1 && { grep -Fq '[GHC-83605]' changed.log || { cat changed.log >&2; exit 1; }; } ); \
	cp NativeOpenInstalledMapProducer.hs recomp_source_upgrade/TwiceSource.hs mp_comp/; \
	( cd mp_comp && $(HC_BASE) -v0 -O1 -fenable-rewrite-rules -DCOMPOSE_RULE -c NativeOpenInstalledMapProducer.hs TwiceSource.hs ); \
	cp mp_comp/*.hi recomp_source_upgrade/TwiceProof.hs mp_comp_cli/; \
	( cd mp_comp_cli && $(HC_BASE) -v0 -O1 -i -i. -fenable-rewrite-rules -c TwiceProof.hs ); \
	( cd mp_comp && $(HC_BASE) -v0 -O1 -fenable-rewrite-rules -DCOMPOSE_RULE -DFORCE_INTERMEDIATE -fforce-recomp -c NativeOpenInstalledMapProducer.hs ); \
	cp mp_comp/NativeOpenInstalledMapProducer.hi mp_comp_cli/; \
	( cd mp_comp_cli && ! $(HC_BASE) -v0 -O1 -i -i. -fenable-rewrite-rules -c TwiceProof.hs > stale.log 2>&1 && { grep -Fq '[GHC-94237]' stale.log || { cat stale.log >&2; exit 1; }; } ); \
	( cd mp_comp && $(HC_BASE) -v0 -O1 -fenable-rewrite-rules -DCOMPOSE_RULE -DFORCE_INTERMEDIATE -c TwiceSource.hs ); \
	cp mp_comp/*.hi mp_comp_cli/; \
	( cd mp_comp_cli && ! $(HC_BASE) -v0 -O1 -i -i. -fenable-rewrite-rules -c TwiceProof.hs > changed.log 2>&1 && { grep -Fq '[GHC-83605]' changed.log || { cat changed.log >&2; exit 1; }; } )

# 2c. Local open family source upgrades and stale objects.
DepRecompLocalOpen:
	@set -euo pipefail; \
	mkdir -p lo_prov lo_cli lo_stale; \
	cp NativeLocalOpenProducer.hs lo_prov/; \
	cp NativeLocalOpen.hs lo_cli/; \
	( cd lo_prov && $(HC_BASE) $(ghcThWayFlags) -v0 -O0 -c NativeLocalOpenProducer.hs ); \
	cp lo_prov/NativeLocalOpenProducer.hi lo_cli/; \
	( cd lo_cli && $(HC_BASE) $(ghcThWayFlags) -v0 -O0 -i -i. -c NativeLocalOpen.hs ); \
	sed 's/^select x _ = x$$/select _ y = y/' NativeLocalOpenProducer.hs > lo_prov/NativeLocalOpenProducer.hs; \
	( cd lo_prov && $(HC_BASE) $(ghcThWayFlags) -v0 -O0 -fforce-recomp -c NativeLocalOpenProducer.hs ); \
	cp lo_prov/NativeLocalOpenProducer.hi lo_cli/; \
	( cd lo_cli && ! $(HC_BASE) $(ghcThWayFlags) -v0 -O0 -i -i. -c NativeLocalOpen.hs > changed.log 2>&1 && grep -Fq 'GHC-83865' changed.log ); \
	cp recomp_source_upgrade/StaleOpen1.hs lo_stale/NativeLocalOpenStale.hs; \
	( cd lo_stale && \
	  $(HC_BASE) -v0 -O0 -c NativeLocalOpenStale.hs && \
	  test -s NativeLocalOpenStale.o && \
	  cp ../recomp_source_upgrade/StaleOpen2.hs NativeLocalOpenStale.hs && \
	  $(HC_BASE) -v0 -O0 -fno-code NativeLocalOpenStale.hs && \
	  cp ../recomp_source_upgrade/StaleOpenBad.hs NativeLocalOpenStale.hs && \
	  ! $(HC_BASE) -v0 -O0 -fforce-recomp -c NativeLocalOpenStale.hs > bad.log 2>&1 && \
	  grep -Fq '[GHC-83865]' bad.log )

# 2d. Implicit existential interfaces: compression levels, HIE files, and a
#     linear let rule.
DepRecompImplicitExistential:
	@set -euo pipefail; \
	mkdir -p ie_prov ie_cli; \
	for level in 1 2 3; do \
	  $(HC_BASE) -v0 -O0 -fwrite-if-compression=$$level -fforce-recomp -c implicit-existential-source/MixedModes.hs -outputdir ie_prov; \
	done; \
	$(HC_BASE) -v0 -O0 -c implicit-existential-source/Vector.hs -outputdir ie_prov; \
	$(HC_BASE) -v0 -O0 -i -iie_prov -fwrite-ide-info -c implicit-existential-source/BarProvider.hs -outputdir ie_prov; \
	$(HC_BASE) -v0 -O0 -i -iie_prov -fwrite-ide-info -c implicit-existential-source/DotHie.hs -outputdir ie_prov; \
	test -s ie_prov/BarProvider.hie && test -s ie_prov/DotHie.hie; \
	$(HC_BASE) -v0 -O2 -fno-omit-interface-pragmas -c implicit-existential-source/LexicalLetProvider.hs -outputdir ie_prov; \
	$(HC_BASE) -v0 -O2 -fno-omit-interface-pragmas -i -iie_prov -c implicit-existential-source/LexicalLinearRule.hs -outputdir ie_prov; \
	cp ie_prov/LexicalLetProvider.hi ie_prov/LexicalLinearRule.hi implicit-existential-source/LexicalLinearRuleMain.hs ie_cli/; \
	( cd ie_cli && \
	  $(HC_BASE) -v0 -O2 -i -i. -fno-omit-interface-pragmas -ddebug-output -ddump-rule-firings -c LexicalLinearRuleMain.hs > firings.log 2>&1 && \
	  test "$$(grep -Fc 'Rule fired: read/linear-let (LexicalLinearRule)' firings.log)" = 2 && \
	  $(HC_BASE) -v0 -O2 LexicalLinearRuleMain.o ../ie_prov/LexicalLinearRule.o ../ie_prov/LexicalLetProvider.o -o run && \
	  test "$$(./run)" = '(5,9)' )

# 3a. Closed-eval object dependency tracking for a returned pair.
DepRecompClosedEval:
	@set -euo pipefail; \
	mkdir -p rp_orig rp_chg rp_lib rp_cli; \
	cp NativeClosedReturnedPairLib.hs rp_orig/; \
	sed 's/^pair n = (n + 1, n)$$/pair n = (n + 2, n)/' NativeClosedReturnedPairLib.hs > rp_chg/NativeClosedReturnedPairLib.hs; \
	( cd rp_orig && $(HC_BASE) $(ghcThWayFlags) -v0 -O0 -fomit-interface-pragmas -fno-write-if-simplified-core -c NativeClosedReturnedPairLib.hs ); \
	( cd rp_chg && $(HC_BASE) $(ghcThWayFlags) -v0 -O0 -fomit-interface-pragmas -fno-write-if-simplified-core -c NativeClosedReturnedPairLib.hs ); \
	cp rp_orig/*.hi rp_orig/*.o rp_lib/; \
	cp NativeClosedReturnedPair.hs rp_cli/; \
	( cd rp_cli && \
	  $(HC_BASE) $(ghcThWayFlags) -v0 -O0 -i -i../rp_lib -c NativeClosedReturnedPair.hs && \
	  $(HC_BASE) $(ghcThWayFlags) -v0 -O0 NativeClosedReturnedPair.o ../rp_lib/NativeClosedReturnedPairLib.o -o run && \
	  test "$$(./run)" = '(2,3)' && \
	  $(HC_BASE) $(ghcThWayFlags) -v1 -O0 -i -i../rp_lib -c NativeClosedReturnedPair.hs > reuse.log 2>&1 && \
	  grep -Fxq 'compilation IS NOT required' reuse.log ); \
	cp rp_chg/NativeClosedReturnedPairLib.o rp_lib/NativeClosedReturnedPairLib.o; \
	( cd rp_cli && ! $(HC_BASE) $(ghcThWayFlags) -v0 -O0 -i -i../rp_lib -c NativeClosedReturnedPair.hs > changed.log 2>&1 && grep -Fq "Couldn't match type" changed.log )

# 3b. Closed family projection through an alias module and a stale object.
DepRecompClosedProjection:
	@set -euo pipefail; \
	mkdir -p pp_prod pp_if; \
	cp recomp_closed_eval/Builder.hs NativeClosedFamilyProjection.hs pp_prod/; \
	( cd pp_prod && $(HC_BASE) $(ghcThWayFlags) -v0 -O0 -fomit-interface-pragmas -fno-write-if-simplified-core -c Builder.hs NativeClosedFamilyProjection.hs ); \
	cp pp_prod/*.hi pp_prod/Builder.o recomp_closed_eval/Alias.hs recomp_closed_eval/Executable.hs pp_if/; \
	( cd pp_if && $(HC_BASE) $(ghcThWayFlags) -v0 -O0 -i -i. -c Alias.hs Executable.hs ); \
	sed 's/^defined n _ = (n, n + 1)$$/defined n _ = (n, n + 2)/' recomp_closed_eval/Builder.hs > pp_prod/Builder.hs; \
	( cd pp_prod && $(HC_BASE) $(ghcThWayFlags) -v0 -O0 -fforce-recomp -fomit-interface-pragmas -fno-write-if-simplified-core -c Builder.hs ); \
	cp pp_prod/Builder.hi pp_prod/Builder.o pp_if/; \
	( cd pp_if && \
	  $(HC_BASE) $(ghcThWayFlags) -v1 -O0 -i -i. -c Alias.hs > reuse.log 2>&1 && \
	  grep -Fq 'compilation IS NOT required' reuse.log && \
	  ! $(HC_BASE) $(ghcThWayFlags) -v0 -O0 -i -i. -c Executable.hs > err.log 2>&1 && \
	  grep -Eq 'GHC-(83865|25897)' err.log )

# 3c. Nested closed and open library dependencies with stale objects.
DepRecompClosedNested:
	@set -euo pipefail; \
	mkdir -p nd_orig nd_chg nd_inner nd_outer; \
	cp NativeClosedListsLib.hs NativeOpenRetryLib.hs nd_orig/; \
	sed 's/^reverseNaturals = reverse$$/reverseNaturals = drop 1/' NativeClosedListsLib.hs > nd_chg/NativeClosedListsLib.hs; \
	sed 's/^total = sum$$/total = (1 +) . sum/' NativeOpenRetryLib.hs > nd_chg/NativeOpenRetryLib.hs; \
	( cd nd_orig && $(HC_BASE) $(ghcThWayFlags) -v0 -O0 -fomit-interface-pragmas -fno-write-if-simplified-core -c NativeClosedListsLib.hs NativeOpenRetryLib.hs ); \
	( cd nd_chg && $(HC_BASE) $(ghcThWayFlags) -v0 -O0 -fomit-interface-pragmas -fno-write-if-simplified-core -c NativeClosedListsLib.hs NativeOpenRetryLib.hs ); \
	mkdir -p nd_inner/lib nd_outer/lib; \
	cp nd_orig/*.hi nd_orig/*.o nd_inner/lib/; \
	cp NativeClosedNestedDependencies.hs nd_inner/; \
	( cd nd_inner && \
	  $(HC_BASE) $(ghcThWayFlags) -v0 -O0 -i -ilib -c NativeClosedNestedDependencies.hs && \
	  $(HC_BASE) $(ghcThWayFlags) -v1 -O0 -i -ilib -c NativeClosedNestedDependencies.hs > reuse.log 2>&1 && \
	  grep -Fxq 'compilation IS NOT required' reuse.log && \
	  cp ../nd_chg/NativeClosedListsLib.o lib/NativeClosedListsLib.o && \
	  ! $(HC_BASE) $(ghcThWayFlags) -v0 -O0 -i -ilib -c NativeClosedNestedDependencies.hs > err.log 2>&1 && \
	  grep -Eq 'GHC-(83865|18872)' err.log ); \
	cp nd_orig/*.hi nd_orig/*.o nd_outer/lib/; \
	cp NativeClosedNestedDependencies.hs nd_outer/; \
	( cd nd_outer && \
	  $(HC_BASE) $(ghcThWayFlags) -v0 -O0 -i -ilib -c NativeClosedNestedDependencies.hs && \
	  cp ../nd_chg/NativeOpenRetryLib.o lib/NativeOpenRetryLib.o && \
	  ! $(HC_BASE) $(ghcThWayFlags) -v0 -O0 -i -ilib -c NativeClosedNestedDependencies.hs > err.log 2>&1 && \
	  grep -Eq 'GHC-(83865|18872)' err.log )

# 3d. Closed sum dependencies and class-op rules under --make.
DepRecompClosedSum:
	@set -euo pipefail; \
	mkdir -p sd_sum; \
	cp NativeClosedSumDependencies.hs NativeClosedSumDependenciesHelper.hs NativeClosedSumDependenciesInstance.hs sd_sum/; \
	( cd sd_sum && \
	  $(HC_BASE) $(ghcThWayFlags) -v0 -O1 -fno-ignore-interface-pragmas -fenable-rewrite-rules -fno-write-if-simplified-core --make -no-link NativeClosedSumDependencies.hs -ddump-rule-firings > rules.log 2>&1 && \
	  grep -Fq 'Class op pick' rules.log && \
	  $(HC_BASE) $(ghcThWayFlags) -v2 -O1 -fno-ignore-interface-pragmas -fenable-rewrite-rules -fno-write-if-simplified-core --make -no-link NativeClosedSumDependencies.hs > skip.log 2>&1 && \
	  grep -Eq 'Skipping[[:space:]]+NativeClosedSumDependencies' skip.log && \
	  sed 's/first/second/g' ../NativeClosedSumDependenciesInstance.hs > NativeClosedSumDependenciesInstance.hs && \
	  ! $(HC_BASE) $(ghcThWayFlags) -v0 -O1 -fno-ignore-interface-pragmas -fenable-rewrite-rules -fno-write-if-simplified-core --make -no-link NativeClosedSumDependencies.hs > changed.log 2>&1 && \
	  grep -Fq 'Expected: NatTag 11' changed.log )

# 3e. Optimised rebuild with a rule firing, and a stale same-module object.
DepRecompClosedOptimised:
	@set -euo pipefail; \
	mkdir -p opt_rb opt_rb_cli sm_stale; \
	cp recomp_closed_eval/Value.hs recomp_closed_eval/Rule.hs recomp_closed_eval/Producer.hs opt_rb/; \
	cp recomp_closed_eval/OptMain.hs opt_rb/Main.hs; \
	( cd opt_rb && \
	  $(HC_BASE) $(ghcThWayFlags) -v0 -O1 -fomit-interface-pragmas -fno-write-if-simplified-core -ddump-rule-firings -ddump-to-file --make Main.hs -o run && \
	  grep -Fq 'Rule fired: score/empty (Rule)' Producer.dump-rule-firings && \
	  test "$$(./run)" = '(29,36)' ); \
	cp opt_rb/*.hi opt_rb/*.o NativeClosedFamilyProjection.hs recomp_closed_eval/OptProof.hs opt_rb_cli/; \
	( cd opt_rb_cli && \
	  $(HC_BASE) $(ghcThWayFlags) -v0 -O0 -i -i. -fomit-interface-pragmas -fno-write-if-simplified-core -c NativeClosedFamilyProjection.hs OptProof.hs && \
	  sed 's/:~: 36$$/:~: 14/' OptProof.hs > Stale.hs && \
	  ! $(HC_BASE) $(ghcThWayFlags) -v0 -O0 -i -i. -fomit-interface-pragmas -fno-write-if-simplified-core -fforce-recomp -c Stale.hs > stale.log 2>&1 && \
	  grep -Fq 'GHC-83865' stale.log ); \
	cp recomp_closed_eval/SameModStale1.hs sm_stale/StaleMod.hs; \
	( cd sm_stale && \
	  $(HC_BASE) $(ghcThWayFlags) -v0 -O0 -c StaleMod.hs && \
	  cp ../recomp_closed_eval/SameModStale2.hs StaleMod.hs && \
	  $(HC_BASE) $(ghcThWayFlags) -v0 -O0 -fno-code StaleMod.hs )

# 4. Change a function body. CASE names the modules that use the function.
#    See recomp_body_uses/run.sh.
DepRecompBodyUses:
	@HC='$(TEST_HC)' HC_OPTS='$(TEST_HC_OPTS) $(ghcThWayFlags) -package-env -' GHC_PKG='$(GHC_PKG)' ./run.sh '$(CASE)'

# 5. Stamp definitions for a stored proof, change them and check the stamps.
DepDefinitionStamps:
	@HC='$(TEST_HC)' HC_OPTS='$(TEST_HC_OPTS) $(ghcThWayFlags) -package-env -' ./run.sh

# 6. -fignore-optim-changes must not keep a proof that depends on a rule.
DepRecompRuleFlag:
	@HC='$(TEST_HC)' HC_OPTS='$(TEST_HC_OPTS) -package-env -' ./run.sh

# A second rule in a module that is on the list of modules with rules.
DepRecompRuleModules:
	@HC='$(TEST_HC)' HC_OPTS='$(TEST_HC_OPTS) -package-env -' GHC_PKG='$(GHC_PKG)' ./run.sh

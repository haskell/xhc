TOP=../../..
include $(TOP)/mk/boilerplate.mk
include $(TOP)/mk/test.mk
SHELL = /bin/bash

HC_BASE = '$(TEST_HC)' $(TEST_HC_OPTS) -package-env -

.PHONY: DepGeneralPlugins

# General GHC plugins on dependent modules.
# Builds the test plugins once at -O0 without a package database, checks the
# hook predicates at -O2, runs the four read-only plugins together across
# -fno-code, -O2 codegen, and typed-hole fits, rejects Core-mutating plugins,
# and verifies latePlugin runs cleanly on native dependent and source-table modules.
DepGeneralPlugins:
	@set -euo pipefail; \
	mkdir -p api_o2 plug nc cg neg_m1 neg_m2 late_ok; \
	$(HC_BASE) -v0 -O2 -package ghc NativePluginsGeneral.hs -outputdir api_o2 -o api_o2/api-check; \
	./api_o2/api-check; \
	$(HC_BASE) -v0 -O0 -dynamic-too -package ghc -i. -odir plug -hidir plug -c \
	  TestTcPlugin.hs \
	  TestSourcePlugin.hs \
	  TestHoleFitPlugin.hs \
	  TestCoreInspectPlugin.hs \
	  TestCoreMutatePlugin.hs \
	  TestLatePlugin.hs; \
	for d in nc cg neg_m1 neg_m2 late_ok; do \
	  ln -sf "$$PWD"/plug/Test* "$$d/"; \
	done; \
	ro_plugs="-fplugin=TestTcPlugin -fplugin=TestSourcePlugin -fplugin=TestHoleFitPlugin -fplugin=TestCoreInspectPlugin"; \
	: > nc/trace; \
	nc_opts="-fplugin-opt=TestTcPlugin:nc/trace -fplugin-opt=TestSourcePlugin:nc/trace -fplugin-opt=TestHoleFitPlugin:nc/trace -fplugin-opt=TestCoreInspectPlugin:nc/trace"; \
	sed 's/module Main (main) where/module DepProg (main) where/' DepProg.hs > nc/DepProg.hs; \
	$(HC_BASE) -v0 -O0 -fno-code -fwrite-interface -XGHC2024 -package ghc -package ghc-experimental -package ghc-internal $$ro_plugs $$nc_opts -i -i. -inc -odir nc -hidir nc -c \
	  mini_dep_base/Data/Nat/Dependent.hs \
	  mini_dep_base/Data/Nat/Dependent/Properties.hs \
	  nc/DepProg.hs; \
	: > cg/trace; \
	cg_opts="-fplugin-opt=TestTcPlugin:cg/trace -fplugin-opt=TestSourcePlugin:cg/trace -fplugin-opt=TestHoleFitPlugin:cg/trace -fplugin-opt=TestCoreInspectPlugin:cg/trace"; \
	cp DepProg.hs cg/DepProg.hs; \
	$(HC_BASE) -v0 -O2 -XGHC2024 -package ghc -package ghc-experimental -package ghc-internal $$ro_plugs $$cg_opts -i -i. -icg -odir cg -hidir cg -c \
	  mini_dep_base/Data/Nat/Dependent.hs \
	  mini_dep_base/Data/Nat/Dependent/Properties.hs \
	  cg/DepProg.hs; \
	$(HC_BASE) -v0 -package ghc-experimental -package ghc-internal cg/Data/Nat/Dependent.o cg/Data/Nat/Dependent/Properties.o cg/Main.o -o cg/prog; \
	./cg/prog; \
	grep -Fq 'tc-init' cg/trace; \
	grep -Fq 'parsed:Main' cg/trace; \
	grep -Fq 'typechecked:Data.Nat.Dependent' cg/trace; \
	grep -Fq 'core:Main:' cg/trace; \
	cp ProofWithHoles.hs nc/; \
	if $(HC_BASE) -v0 -O0 -fno-code -fwrite-interface -frefinement-level-hole-fits=1 -XGHC2024 -package ghc -package ghc-experimental -package ghc-internal $$ro_plugs -i -i. -inc -odir nc -hidir nc -c nc/ProofWithHoles.hs > nc/holes.log 2>&1; then cat nc/holes.log; exit 1; fi; \
	grep -Fq 'pluginSynthesizedFit' nc/holes.log; grep -Fq 'sawGlobalPairAtSkolem' nc/holes.log; grep -Fq 'sawSigSkolR1InScope' nc/holes.log; grep -Fq 'Refl ::' nc/holes.log; grep -Fq 'plusZero (_ :: Nat)' nc/holes.log; \
	if $(HC_BASE) -v0 -O0 -package ghc -fplugin=TestCoreMutatePlugin -i -i. -odir neg_m1 -hidir neg_m1 -c BadLookup.hs > neg_m1/out.log 2>&1; then cat neg_m1/out.log; exit 1; fi; \
	grep -Eq '\[GHC-(70565|68947)\]' neg_m1/out.log; \
	cp MutatedProvider.hs MutatedClient.hs neg_m2/; \
	if $(HC_BASE) -v0 -O0 -package ghc -fplugin=TestCoreMutatePlugin -i -i. -ineg_m2 -odir neg_m2 -hidir neg_m2 -c neg_m2/MutatedProvider.hs neg_m2/MutatedClient.hs > neg_m2/out.log 2>&1; then cat neg_m2/out.log; exit 1; fi; \
	grep -Eq '\[GHC-(70565|68947|05617)\]' neg_m2/out.log; \
	: > late_ok/trace; \
	$(HC_BASE) -v0 -O0 -package ghc -fplugin=TestLatePlugin -fplugin-opt=TestLatePlugin:late_ok/trace -i -i. -ilate_ok -odir late_ok -hidir late_ok -c NativeLate.hs; \
	grep -Fq 'late:NativeLate:' late_ok/trace; \
	cp DepProg.hs late_ok/DepProg.hs; \
	$(HC_BASE) -v0 -O2 -XGHC2024 -package ghc -package ghc-experimental -package ghc-internal -fplugin=TestLatePlugin -fplugin-opt=TestLatePlugin:late_ok/trace -i -i. -ilate_ok -odir late_ok -hidir late_ok -c \
	  mini_dep_base/Data/Nat/Dependent.hs \
	  mini_dep_base/Data/Nat/Dependent/Properties.hs \
	  late_ok/DepProg.hs; \
	$(HC_BASE) -v0 -package ghc-experimental -package ghc-internal late_ok/Data/Nat/Dependent.o late_ok/Data/Nat/Dependent/Properties.o late_ok/Main.o -o late_ok/prog; \
	./late_ok/prog; \
	grep -Fq 'late:Data.Nat.Dependent:' late_ok/trace; \
	grep -Fq 'late:Main:' late_ok/trace

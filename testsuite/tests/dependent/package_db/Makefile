TOP=../../..
include $(TOP)/mk/boilerplate.mk
include $(TOP)/mk/test.mk
SHELL = /bin/bash

HC_BASE = '$(TEST_HC)' $(TEST_HC_OPTS) -package-env -
HC_SHARED = '$(TEST_HC)' $(filter-out -rtsopts, $(TEST_HC_OPTS)) -package-env -

.PHONY: DepInstalledBootIfaceDb DepHoleFitsPackageDb DepPackageFacadeDb DepInstalledProofRecomp DepInstalledProofIncremental DepInstalledProofPatSyn DepInstalledProofClosedEval DepDefinitionHash

# Cloned ghc-internal interface-only boot DB (built once for Upper, Not, and Pair).
DepInstalledBootIfaceDb:
	@set -euo pipefail; \
	libdir="$$('$(TEST_HC)' --print-libdir)"; \
	'$(RUNGHC)' installed_boot_db/clone_boot_iface_db.hs "$$libdir" '$(GHC_PKG)' boot_out; \
	db_flags="-clear-package-db -package-db ../boot_out/db"; \
	if_dir="../boot_out/interfaces"; \
	mkdir -p not_work; \
	cp OpenMapWorker.hs InstalledNotSource.hs InstalledNotProof.hs \
	   installed_boot_db/Override.hs installed_boot_db/Bridge.hs installed_boot_db/Call.hs installed_boot_db/Empty.hs not_work/; \
	( cd not_work && \
	  $(HC_BASE) -v0 -O0 -fomit-interface-pragmas -fno-write-if-simplified-core -c OpenMapWorker.hs && \
	  rm -f OpenMapWorker.hs OpenMapWorker.o && \
	  $(HC_BASE) $$db_flags -v0 -O0 -fomit-interface-pragmas -fno-write-if-simplified-core -c InstalledNotSource.hs && \
	  rm -f InstalledNotSource.hs InstalledNotSource.o && \
	  $(HC_BASE) $$db_flags -v0 -O0 -fomit-interface-pragmas -fno-write-if-simplified-core -c InstalledNotProof.hs && \
	  rflags="-fenable-rewrite-rules -fno-omit-interface-pragmas -fno-ignore-interface-pragmas -Wno-orphans -Wno-inline-rule-shadowing"; \
	  $(HC_BASE) $$db_flags -v0 -O0 $$rflags -c Override.hs Bridge.hs && \
	  rm -f Override.o Bridge.o && \
	  $(HC_BASE) $$db_flags -v0 -O1 $$rflags -ddump-rule-firings -c Call.hs > fired.log && \
	  grep -Fq 'Rule fired: not/override' fired.log && \
	  $(HC_BASE) $$db_flags -v0 -O0 $$rflags -c Empty.hs && \
	  sed -e 's/module InstalledNotProof/module Ruled/' -e 's/import InstalledNotSource/import Bridge/' InstalledNotProof.hs > Ruled.hs && \
	  ! $(HC_BASE) $$db_flags -v0 -O0 $$rflags -c Ruled.hs > rule.log 2>&1 && \
	  grep -Fq '[GHC-83605]' rule.log ); \
	mkdir -p pair_exp pair_cli pair_staged; \
	cp PreludePairExport.hs WrongRigidPair.hs pair_exp/; \
	( cd pair_exp && \
	  $(HC_BASE) $(ghcThWayFlags) $$db_flags -v0 -O0 -i -fno-omit-interface-pragmas -c PreludePairExport.hs && \
	  cp PreludePairExport.hi "$$if_dir/" && \
	  ! $(HC_BASE) $(ghcThWayFlags) $$db_flags -v0 -O0 -i "-i$$if_dir" -c WrongRigidPair.hs > rej.log 2>&1 && \
	  grep -Fq '[GHC-25897]' rej.log ); \
	cp NativeOpenInstalledPair.hs WrongGroundPair.hs WrongPairNamespace.hs pair_cli/; \
	( cd pair_cli && \
	  $(HC_BASE) $(ghcThWayFlags) $$db_flags -v0 -O0 -i "-i$$if_dir" -c NativeOpenInstalledPair.hs && \
	  ! $(HC_BASE) $(ghcThWayFlags) $$db_flags -v0 -O0 -i "-i$$if_dir" -c WrongGroundPair.hs > g.log 2>&1 && \
	  grep -Eq 'GHC-(83865|18872)' g.log && \
	  ! $(HC_BASE) $(ghcThWayFlags) $$db_flags -v0 -O0 -i "-i$$if_dir" -c WrongPairNamespace.hs > ns.log 2>&1 && \
	  grep -Fq '[GHC-37479]' ns.log && \
	  $(HC_BASE) $(ghcThWayFlags) -v0 -O0 NativeOpenInstalledPair.o ../pair_exp/PreludePairExport.o -o client && \
	  ./client > actual.out && \
	  diff -u ../NativeOpenInstalledPair.stdout actual.out ); \
	cp InstalledStagedPair.hs WrongPairRule.hs pair_staged/; \
	( cd pair_staged && \
	  ! $(HC_BASE) $(ghcThWayFlags) -v0 -O0 -fno-omit-interface-pragmas -fenable-rewrite-rules -c InstalledStagedPair.hs > staged.log 2>&1 && \
	  test "$$(grep -Fc '[GHC-83605]' staged.log)" = 2 && \
	  ! $(HC_BASE) $(ghcThWayFlags) -v0 -O0 -i -i. "-i$$if_dir" -fno-ignore-interface-pragmas -fenable-rewrite-rules -c WrongPairRule.hs > wr.log 2>&1 && \
	  grep -Fq '[GHC-83605]' wr.log )

# A hole-fit search in GHCi and in --make mode loads the type of an installed
# function that mentions the table of fst. GHC builds that table while it
# loads the interface, inside dontLeakTheHUG.
# See Note [Source tables of imported functions] in GHC.Tc.Gen.ImportedTable.
DepHoleFitsPackageDb:
	@set -euo pipefail; \
	libdir="$$('$(TEST_HC)' --print-libdir)"; \
	unit="tiny-0.1"; \
	base_id="$$('$(GHC_PKG)' --global-package-db "$$libdir/package.conf.d" --no-user-package-db field base id --simple-output | head -n1)"; \
	mkdir -p hf_lib hf_cli; \
	cp package_hole_fits/Lib.hs hf_lib/; \
	( cd hf_lib && $(HC_BASE) -v0 -O0 -hide-all-packages -package base -this-unit-id "$$unit" -dynamic-too -c Lib.hs ); \
	'$(GHC_PKG)' init hf_db; \
	printf 'name: tiny\nversion: 0.1\nid: %s\nkey: %s\nexposed: True\nexposed-modules: Lib\nimport-dirs: "%s/hf_lib"\ndepends: %s\n' \
	  "$$unit" "$$unit" "$$PWD" "$$base_id" | '$(GHC_PKG)' --global-package-db "$$libdir/package.conf.d" --no-user-package-db --package-db hf_db register - >/dev/null; \
	cp package_hole_fits/Client.hs hf_cli/; \
	( cd hf_cli && \
	  flags="-hide-all-packages -package base -package-db ../hf_db -package-id $$unit"; \
	  ! $(HC_BASE) -v0 $$flags --make -no-link Client.hs > make.log 2>&1 && \
	  grep -Fq 'GHC-88464' make.log && ! grep -Fq 'panic' make.log && \
	  printf ':load Client.hs\n:quit\n' | '$(TEST_HC)' $(TEST_HC_OPTS_INTERACTIVE) -package-env - $$flags > ghci.log 2>&1; \
	  grep -Fq 'GHC-88464' ghci.log && ! grep -Fq 'panic' ghci.log )

# Replace only the stored Core of an installed module. Claim uses its
# equations, but Plain uses only the ordinary interface. A stale Claim
# would let Client prove False :~: True.
# See Note [Installed proof dependencies] in GHC.Iface.Make.
DepInstalledProofRecomp:
	@set -euo pipefail; \
	libdir="$$('$(TEST_HC)' --print-libdir)"; \
	pkg() { '$(GHC_PKG)' --global-package-db "$$libdir/package.conf.d" --no-user-package-db "$$@"; }; \
	base="$$(pkg field base id --simple-output)"; \
	pkg init db; \
	register_unit() { \
	  printf 'name: %s\nversion: 0.1\nid: %s-0.1\nkey: %s-0.1\nexposed: True\nexposed-modules: %s\nimport-dirs: "%s/%s"\ndepends: %s\n' \
	    "$$1" "$$1" "$$1" "$$2" "$$PWD" "$$1" "$$3" | pkg --package-db db register - >/dev/null; \
	}; \
	hc() { $(HC_BASE) -v0 -O0 -i -hide-all-packages -package-id "$$base" -package-db db "$$@"; }; \
	home_build() { hc --make -no-link -v2 -fno-force-recomp -package-id provider-0.1 -ihome -outputdir home "$$@"; }; \
	mkdir provider proof home original changed clean; \
	cp installed_proof/Provider.hs original/; \
	sed 's/True _ = True/True _ = False/' original/Provider.hs > changed/Provider.hs; \
	for dir in original changed; do \
	  hc -this-unit-id provider-0.1 -fno-write-if-self-recomp -fomit-interface-pragmas \
	    -fwrite-if-simplified-core -fno-write-source-equations -outputdir "$$dir" -c "$$dir/Provider.hs"; \
	  '$(TEST_HC)' --show-iface "$$dir/Provider.hi" | grep 'ABI hash:' > "$$dir/abi"; \
	done; \
	cmp original/abi changed/abi; \
	cp original/Provider.hi provider/; \
	register_unit provider Provider "$$base"; \
	cp installed_proof/Claim.hs installed_proof/Client.hs home/; \
	home_build home/Claim.hs installed_proof/Plain.hs > initial.log 2>&1; \
	home_build home/Claim.hs > unchanged.log 2>&1; \
	grep -Eq 'Skipping +Claim([[:space:]]|$$)' unchanged.log; \
	hc -package-id provider-0.1 -this-unit-id proof-0.1 -fno-write-if-self-recomp \
	  -outputdir proof -c installed_proof/Claim.hs; \
	'$(TEST_HC)' --show-iface proof/Claim.hi > proof.iface; \
	grep -Fq 'Provider.T:observe' proof.iface; \
	if grep -Fq '[self-recomp]' proof.iface; then exit 1; fi; \
	register_unit proof Claim "$$base provider-0.1"; \
	sed 's/False :~: True/True :~: True/' installed_proof/Client.hs > clean/Client.hs; \
	hc -package-id proof-0.1 -outputdir clean -c clean/Client.hs; \
	cp changed/Provider.hi provider/; \
	home_build installed_proof/Plain.hs > plain.log 2>&1; \
	grep -Eq 'Skipping +Plain([[:space:]]|$$)' plain.log; \
	if home_build home/Client.hs > home.log 2>&1; then exit 1; fi; \
	grep -Eq 'Compiling +Claim([[:space:]]|$$)' home.log; \
	grep -Eq 'Claim.hs:.*error: \[GHC-83865\]' home.log; \
	grep -Fq 'Refl' home.log; \
	if grep -Eq 'Compiling +Client([[:space:]]|$$)' home.log; then exit 1; fi; \
	if hc -fforce-recomp -package-id proof-0.1 -outputdir clean -c installed_proof/Client.hs \
	    > installed.log 2>&1; then exit 1; fi; \
	grep -Fo '[GHC-94237]' installed.log; \
	sed 's/:~: True/:~: False/' installed_proof/Claim.hs > clean/Claim.hs; \
	hc -package-id provider-0.1 -outputdir clean -c clean/Claim.hs

# Incremental --make against a stale installed proof must report GHC-94237
# rather than GHC-61689 for both direct and forwarded proofs at O0/O2 and
# static/dynamic, while preserving unchanged skips and removed-import builds.
# See Note [Do not cache stale proof interfaces] in GHC.Iface.Load.
DepInstalledProofIncremental:
	@set -euo pipefail; \
	libdir="$$('$(TEST_HC)' --print-libdir)"; \
	pkg() { '$(GHC_PKG)' --global-package-db "$$libdir/package.conf.d" --no-user-package-db "$$@"; }; \
	base="$$(pkg field base id --simple-output)"; \
	for opt in O0 O2; do \
	  mkdir -p "$$opt"/{provider,proof,forwarding,original,changed}; \
	  ( cd "$$opt" && \
	    pkg init db && \
	    register_unit() { \
	      printf 'name: %s\nversion: 0.1\nid: %s-0.1\nkey: %s-0.1\nexposed: True\nexposed-modules: %s\nimport-dirs: "%s/%s"\ndepends: %s\n' \
	        "$$1" "$$1" "$$1" "$$2" "$$PWD" "$$1" "$$3" | pkg --package-db db register - >/dev/null; \
	    } && \
	    hc() { $(HC_BASE) -v0 -"$$opt" -i -hide-all-packages -package-id "$$base" -package-db db -fdiagnostics-color=never "$$@"; } && \
	    cp ../installed_proof/Provider.hs original/ && \
	    sed 's/True _ = True/True _ = False/' original/Provider.hs > changed/Provider.hs && \
	    for dir in original changed; do \
	      hc -dynamic-too -this-unit-id provider-0.1 -fno-write-if-self-recomp \
	        -fomit-interface-pragmas -fwrite-if-simplified-core -fno-write-source-equations \
	        -outputdir "$$dir" -c "$$dir/Provider.hs" && \
	      '$(TEST_HC)' --show-iface "$$dir/Provider.hi" | grep 'ABI hash:' > "$$dir/abi"; \
	    done && \
	    cmp original/abi changed/abi && \
	    cp original/Provider.*hi provider/ && \
	    register_unit provider Provider "$$base" && \
	    hc -dynamic-too -package-id provider-0.1 -this-unit-id proof-0.1 -fno-write-if-self-recomp \
	      -outputdir proof -c ../installed_proof/Claim.hs && \
	    register_unit proof Claim "$$base provider-0.1" && \
	    hc -dynamic-too -package-id proof-0.1 -this-unit-id forwarding-0.1 -fno-write-if-self-recomp \
	      -outputdir forwarding -c ../installed_proof/Pass.hs && \
	    register_unit forwarding Pass "$$base proof-0.1" && \
	    for via in Claim Pass; do \
	      uid=proof-0.1; if [ "$$via" = Pass ]; then uid=forwarding-0.1; fi; \
	      for mode in static dynamic; do \
	        here="$$via-$$mode"; \
	        mkdir -p "$$here" "$$here/fresh" "$$here/empty_imp"; \
	        sed -e 's/False :~: True/True :~: True/' -e "s/import Claim/import $$via/" \
	          ../installed_proof/Client.hs > "$$here/Client.hs"; \
	        cp original/Provider.*hi provider/; \
	        hc -v2 -"$$mode" -package-id "$$uid" --make -no-link -outputdir "$$here" "$$here/Client.hs" > "$$here/orig.log" 2>&1; \
	        hc -v2 -"$$mode" -package-id "$$uid" --make -no-link -outputdir "$$here" "$$here/Client.hs" > "$$here/skip.log" 2>&1; \
	        grep -Eq 'Skipping +Client([[:space:]]|$$)' "$$here/skip.log"; \
	        printf 'module Client where\nimport %s ()\nok :: Int\nok = 1\n' "$$via" > "$$here/empty_imp/Client.hs"; \
	        hc -v2 -"$$mode" -package-id "$$uid" --make -no-link -outputdir "$$here/empty_imp" "$$here/empty_imp/Client.hs" > "$$here/empty_imp/orig.log" 2>&1; \
	        cp changed/Provider.*hi provider/; \
	        if hc -v2 -"$$mode" -package-id "$$uid" --make -no-link -outputdir "$$here" "$$here/Client.hs" > "$$here/after.log" 2>&1; then exit 1; fi; \
	        grep -q 'Compiling Client' "$$here/after.log"; \
	        grep -Fq '[GHC-94237]' "$$here/after.log"; \
	        if grep -Fq '[GHC-61689]' "$$here/after.log"; then exit 1; fi; \
	        grep -Fq "Rebuild ‘$$via’" "$$here/after.log"; \
	        if hc -v2 -"$$mode" -package-id "$$uid" --make -no-link -outputdir "$$here/fresh" "$$here/Client.hs" > "$$here/fresh.log" 2>&1; then exit 1; fi; \
	        grep -Fq '[GHC-94237]' "$$here/fresh.log"; \
	        grep -Fq "Rebuild ‘$$via’" "$$here/fresh.log"; \
	        if hc -v2 -"$$mode" -package-id "$$uid" --make -no-link -outputdir "$$here/empty_imp" "$$here/empty_imp/Client.hs" > "$$here/empty_imp/after.log" 2>&1; then exit 1; fi; \
	        grep -Fq '[GHC-94237]' "$$here/empty_imp/after.log"; \
	        printf 'module Client where\nok :: Int\nok = 42\n' > "$$here/Client.hs"; \
	        hc -v2 -"$$mode" -package-id "$$uid" --make -no-link -outputdir "$$here" "$$here/Client.hs" > "$$here/removed.log" 2>&1; \
	        grep -q 'Compiling Client' "$$here/removed.log"; \
	      done; \
	    done ); \
	done

# Installed package facade DB hiding internal retained vector representations.
DepPackageFacadeDb:
	@set -euo pipefail; \
	libdir="$$('$(TEST_HC)' --print-libdir)"; \
	unit="retained-vector-facade-0.1"; \
	base_id="$$('$(GHC_PKG)' --global-package-db "$$libdir/package.conf.d" --no-user-package-db field base id --simple-output | head -n1)"; \
	exp_id="$$('$(GHC_PKG)' --global-package-db "$$libdir/package.conf.d" --no-user-package-db field ghc-experimental id --simple-output | head -n1)"; \
	ar_cmd="$$('$(TEST_HC)' --info | sed -n 's/^ ,("ar command","\(.*\)")$$/\1/p')"; \
	mkdir -p fac_prov fac_lib fac_cli; \
	cp PackedVecLibrary.hs RetainedCharVector.hs RetainedCharLength.hs RetainedCharProjection.hs package_facade_db/PublicVector.hs fac_prov/; \
	( cd fac_prov && \
	  $(HC_BASE) -v0 -O2 -i -i. -hide-all-packages -package base -package-id "$$exp_id" -fwrite-source-equations -this-unit-id "$$unit" --make -no-link PublicVector.hs && \
	  cp ./*.hi ../fac_lib/ && \
	  "$$ar_cmd" rcs "../fac_lib/libHS$$unit.a" ./*.o ); \
	'$(GHC_PKG)' init fac_db; \
	printf 'name: retained-vector-facade\nversion: 0.1\nid: %s\nkey: %s\nexposed: True\nexposed-modules: PublicVector\nhidden-modules: PackedVecLibrary RetainedCharVector RetainedCharLength RetainedCharProjection\nimport-dirs: "%s/fac_lib"\nlibrary-dirs: "%s/fac_lib"\nhs-libraries: HS%s\ndepends: %s %s\n' \
	  "$$unit" "$$unit" "$$PWD" "$$PWD" "$$unit" "$$base_id" "$$exp_id" | '$(GHC_PKG)' --global-package-db "$$libdir/package.conf.d" --no-user-package-db --package-db fac_db register - >/dev/null; \
	cp package_facade_db/FacadeMain.hs fac_cli/Main.hs; \
	cp package_facade_db/FacadeForward.hs package_facade_db/FacadeForge.hs package_facade_db/FacadeHidden.hs fac_cli/; \
	( cd fac_cli && \
	  cflags="-v0 -i -i. -hide-all-packages -package base -static -package-db ../fac_db -package-id $$unit"; \
	  for opt in -O0 -O2; do \
	    $(HC_BASE) $$cflags $$opt -fforce-recomp Main.hs -o observe || exit 1; \
	    test "$$(./observe)" = '(1,"r")' || exit 1; \
	    $(HC_BASE) $$cflags $$opt -fforce-recomp -c FacadeForward.hs || exit 1; \
	  done && \
	  ! $(HC_BASE) $$cflags -fforce-recomp -DWRONG -c FacadeForward.hs > wrong.log 2>&1 && \
	  grep -Fq 'GHC-83865' wrong.log && \
	  ! $(HC_BASE) $$cflags -fforce-recomp -c FacadeForge.hs > forge.log 2>&1 && \
	  grep -Fq 'GHC-01928' forge.log && \
	  ! $(HC_BASE) $$cflags -fforce-recomp -c FacadeHidden.hs > hidden.log 2>&1 && \
	  grep -Fq 'GHC-87110' hidden.log )

# Imported pattern-synonym helpers inlined into a published source table (and
# transitive chains A.Flag1 -> B.Flag2 -> C.g) must record provider hashes in
# ghc.installed-proof-deps.v1 even when the defining module has no local proof.
DepInstalledProofPatSyn:
	@set -euo pipefail; \
	libdir="$$('$(TEST_HC)' --print-libdir)"; \
	pkg() { '$(GHC_PKG)' --global-package-db "$$libdir/package.conf.d" --no-user-package-db "$$@"; }; \
	base="$$(pkg field base id --simple-output)"; \
	for opt in O0 O2; do \
	  rm -rf "run_$$opt"; \
	  mkdir -p "run_$$opt"/{pkgA,pkgA_changed,pkgB,pkgC,pkgD,pkgMid,pkgTrans,pkgTransCli}; \
	  ( cd "run_$$opt"; \
	    pkg init db; \
	    reg() { \
	      printf 'name: %s\nversion: 0.1\nid: %s-0.1\nkey: %s-0.1\nexposed: True\nexposed-modules: %s\nimport-dirs: "%s/%s"\ndepends: %s\n' \
	        "$$1" "$$1" "$$1" "$$2" "$$PWD" "$$1" "$$3" | pkg --package-db db register - >/dev/null; \
	    }; \
	    hc() { $(HC_BASE) -v0 "-$$opt" -i -hide-all-packages -package-id "$$base" -package-db db "$$@"; }; \
	    printf '{-# LANGUAGE DependentTypes, PatternSynonyms #-}\nmodule A (data Flag) where\npattern Flag :: Bool\npattern Flag = True\n' > pkgA/A.hs; \
	    printf '{-# LANGUAGE DependentTypes, PatternSynonyms #-}\nmodule A (data Flag) where\npattern Flag :: Bool\npattern Flag = False\n' > pkgA_changed/A.hs; \
	    hc -this-unit-id pkgA-0.1 -fno-write-if-self-recomp -outputdir pkgA -c pkgA/A.hs; \
	    hc -this-unit-id pkgA-0.1 -fno-write-if-self-recomp -outputdir pkgA_changed -c pkgA_changed/A.hs; \
	    reg pkgA A "$$base"; \
	    printf '{-# LANGUAGE DependentTypes, PatternSynonyms #-}\nmodule B (g(..)) where\nimport A\ng :: () -> Bool\ng () = Flag\n' > pkgB/B.hs; \
	    hc -package-id pkgA-0.1 -this-unit-id pkgB-0.1 -fno-write-if-self-recomp -outputdir pkgB -c pkgB/B.hs; \
	    '$(TEST_HC)' --show-iface pkgB/B.hi > B.iface; \
	    grep -Fq 'T:g' B.iface; \
	    grep -Fq 'ghc.installed-proof-deps.v1' B.iface; \
	    reg pkgB B "$$base pkgA-0.1"; \
	    printf '{-# LANGUAGE DependentTypes, PatternSynonyms #-}\nmodule Mid (data Flag2) where\nimport A\npattern Flag2 :: Bool\npattern Flag2 = Flag\n' > pkgMid/Mid.hs; \
	    hc -package-id pkgA-0.1 -this-unit-id pkgMid-0.1 -fno-write-if-self-recomp -outputdir pkgMid -c pkgMid/Mid.hs; \
	    '$(TEST_HC)' --show-iface pkgMid/Mid.hi > Mid.iface; \
	    grep -Fq 'ghc.installed-proof-deps.v1' Mid.iface; \
	    reg pkgMid Mid "$$base pkgA-0.1"; \
	    printf '{-# LANGUAGE DependentTypes, PatternSynonyms #-}\nmodule Trans (h(..)) where\nimport Mid\nh :: () -> Bool\nh () = Flag2\n' > pkgTrans/Trans.hs; \
	    hc -package-id pkgMid-0.1 -this-unit-id pkgTrans-0.1 -fno-write-if-self-recomp -outputdir pkgTrans -c pkgTrans/Trans.hs; \
	    '$(TEST_HC)' --show-iface pkgTrans/Trans.hi > Trans.iface; \
	    grep -Fq 'T:h' Trans.iface; \
	    grep -Fq 'ghc.installed-proof-deps.v1' Trans.iface; \
	    reg pkgTrans Trans "$$base pkgMid-0.1"; \
	    printf '{-# LANGUAGE DependentTypes #-}\nmodule C where\nimport Data.Type.Equality ((:~:)(..))\nimport B\nok :: g '\''() :~: True\nok = Refl\n' > pkgC/C.hs; \
	    hc -package-id pkgB-0.1 -outputdir pkgC -c pkgC/C.hs; \
	    printf '{-# LANGUAGE DependentTypes #-}\nmodule D where\nimport Data.Type.Equality ((:~:)(..))\nimport Trans\nok :: h '\''() :~: True\nok = Refl\n' > pkgTransCli/D.hs; \
	    hc -package-id pkgTrans-0.1 -outputdir pkgTransCli -c pkgTransCli/D.hs; \
	    cp pkgA_changed/A.hi pkgA/A.hi; \
	    if hc -package-id pkgB-0.1 -outputdir pkgD -c pkgC/C.hs > direct_stale.log 2>&1; then exit 1; fi; \
	    grep -Fq '[GHC-94237]' direct_stale.log; \
	    if hc -package-id pkgTrans-0.1 -outputdir pkgD -c pkgTransCli/D.hs > trans_stale.log 2>&1; then exit 1; fi; \
	    grep -Fq '[GHC-94237]' trans_stale.log ); \
	done

# Closed compile-time evaluation against installed packages must record and
# validate compiled library hashes of every transitively linked external unit:
# - Hole B: direct closed call against a provider compiled without
#   -fwrite-if-simplified-core whose interface hash does not change.
# - Hole A: transitive closed call through an ordinary installed module without
#   -XDependentTypes whose interface does not change when the provider changes.
# See Note [Installed proof dependencies] in GHC.Iface.Make.
DepInstalledProofClosedEval:
	@set -euo pipefail; \
	libdir="$$('$(TEST_HC)' --print-libdir)"; \
	ghc_ver="$$('$(TEST_HC)' --numeric-version)"; \
	ar_cmd="$$('$(TEST_HC)' --info | sed -n 's/^ ,("ar command","\(.*\)")$$/\1/p')"; \
	pkg() { '$(GHC_PKG)' --global-package-db "$$libdir/package.conf.d" --no-user-package-db "$$@"; }; \
	base="$$(pkg field base id --simple-output | head -n1)"; \
	rm -rf ce_work; \
	mkdir -p ce_work/{provB_orig,provB_chg,provB,proofB,passB,cliB,cliB_inc,cliB_fwd,provA_orig,provA_chg,provA,midA,proofA,passA,homeA,cliA,cliA_inc,cliA_fwd}; \
	( cd ce_work; \
	  pkg init db; \
	  reg_lib() { \
	    printf 'name: %s\nversion: 0.1\nid: %s-0.1\nkey: %s-0.1\nexposed: True\nexposed-modules: %s\nimport-dirs: "%s/%s"\nlibrary-dirs: "%s/%s"\ndynamic-library-dirs: "%s/%s"\nhs-libraries: HS%s-0.1\ndepends: %s\n' \
	      "$$1" "$$1" "$$1" "$$2" "$$PWD" "$$3" "$$PWD" "$$3" "$$PWD" "$$3" "$$1" "$$4" \
	      | pkg --package-db db register - >/dev/null; \
	  }; \
	  reg_iface() { \
	    printf 'name: %s\nversion: 0.1\nid: %s-0.1\nkey: %s-0.1\nexposed: True\nexposed-modules: %s\nimport-dirs: "%s/%s"\ndepends: %s\n' \
	      "$$1" "$$1" "$$1" "$$2" "$$PWD" "$$3" "$$4" \
	      | pkg --package-db db register - >/dev/null; \
	  }; \
	  hc() { $(HC_BASE) -v0 -O0 -i -hide-all-packages -package-id "$$base" -package-db db -fdiagnostics-color=never "$$@"; }; \
	  hc_shared() { $(HC_SHARED) -v0 -O0 -i -hide-all-packages -package-id "$$base" -package-db db -fdiagnostics-color=never "$$@"; }; \
	  \
	  : "=== Hole B: direct ClosedEval without -fwrite-if-simplified-core ==="; \
	  printf 'module ProvB (observeB) where\nobserveB :: Bool -> Bool\nobserveB True = True\nobserveB False = False\n' > provB_orig/ProvB.hs; \
	  printf 'module ProvB (observeB) where\nobserveB :: Bool -> Bool\nobserveB True = False\nobserveB False = False\n' > provB_chg/ProvB.hs; \
	  for dir in provB_orig provB_chg; do \
	    hc -dynamic-too -this-unit-id provB-0.1 -fno-write-if-self-recomp \
	      -fomit-interface-pragmas -fno-write-if-simplified-core -fno-write-source-equations \
	      -outputdir "$$dir" -c "$$dir/ProvB.hs"; \
	    hc_shared -dynamic -shared -package-id "$$base" "$$dir/ProvB.dyn_o" \
	      -o "$$dir/libHSprovB-0.1-ghc$$ghc_ver$(dllext)"; \
	    "$$ar_cmd" rcs "$$dir/libHSprovB-0.1.a" "$$dir/ProvB.o"; \
	    '$(TEST_HC)' --show-iface "$$dir/ProvB.hi" | grep -E 'ABI hash:|interface hash:' > "$$dir/hashes"; \
	  done; \
	  cmp provB_orig/hashes provB_chg/hashes; \
	  cp provB_orig/ProvB.hi provB_orig/ProvB.dyn_hi "provB_orig/libHSprovB-0.1-ghc$$ghc_ver$(dllext)" provB_orig/libHSprovB-0.1.a provB/; \
	  reg_lib provB ProvB provB "$$base"; \
	  printf '{-# LANGUAGE DependentTypes, DataKinds, TypeOperators, GADTs #-}\nmodule ClaimB (claimB) where\nimport Data.Type.Equality ((:~:)(..))\nimport ProvB (observeB (..))\nclaimB :: forall (b :: Bool). (b ~ '\''True) => observeB b :~: '\''True\nclaimB = Refl\n' > proofB/ClaimB.hs; \
	  hc -dynamic-too -package-id provB-0.1 -this-unit-id proofB-0.1 -fno-write-if-self-recomp -outputdir proofB -c proofB/ClaimB.hs; \
	  '$(TEST_HC)' --show-iface proofB/ClaimB.hi > proofB.iface; \
	  grep -Fq 'ProvB.U:observeB' proofB.iface; \
	  grep -Fq 'ghc.installed-proof-units.v1' proofB.iface; \
	  reg_iface proofB ClaimB proofB "$$base provB-0.1"; \
	  printf 'module PassB (claimB) where\nimport ClaimB (claimB)\n' > passB/PassB.hs; \
	  hc -dynamic-too -package-id proofB-0.1 -this-unit-id passB-0.1 -fno-write-if-self-recomp -outputdir passB -c passB/PassB.hs; \
	  '$(TEST_HC)' --show-iface passB/PassB.hi > passB.iface; \
	  grep -Fq 'ghc.installed-proof-units.v1' passB.iface; \
	  reg_iface passB PassB passB "$$base proofB-0.1"; \
	  printf '{-# LANGUAGE DependentTypes, DataKinds, TypeOperators, GADTs, TypeApplications #-}\nmodule ClientB where\nimport Data.Type.Equality ((:~:)(..), sym, trans)\nimport ClaimB (claimB)\nimport ProvB (observeB (..))\ncheck :: '\''True :~: '\''True\ncheck = trans (sym (claimB @'\''True)) (claimB @'\''True)\n' > cliB_inc/ClientB.hs; \
	  hc -v2 -package-id proofB-0.1 -package-id provB-0.1 --make -no-link -outputdir cliB_inc cliB_inc/ClientB.hs > cliB_inc/orig.log 2>&1; \
	  hc -v2 -package-id proofB-0.1 -package-id provB-0.1 --make -no-link -outputdir cliB_inc cliB_inc/ClientB.hs > cliB_inc/skip.log 2>&1; \
	  grep -Eq 'Skipping +ClientB([[:space:]]|$$)' cliB_inc/skip.log; \
	  printf '{-# LANGUAGE DependentTypes, DataKinds, TypeOperators, GADTs, TypeApplications #-}\nmodule ExploitB where\nimport Data.Type.Equality ((:~:)(..), sym, trans)\nimport ClaimB (claimB)\nimport ProvB (observeB (..))\nnowFalse :: forall (b :: Bool). (b ~ '\''True) => observeB b :~: '\''False\nnowFalse = Refl\nabsurd :: '\''False :~: '\''True\nabsurd = trans (sym (nowFalse @'\''True)) (claimB @'\''True)\n' > cliB/ExploitB.hs; \
	  sed 's/import ClaimB/import PassB/' cliB/ExploitB.hs > cliB_fwd/ExploitBFwd.hs; \
	  cp provB_chg/ProvB.hi provB_chg/ProvB.dyn_hi "provB_chg/libHSprovB-0.1-ghc$$ghc_ver$(dllext)" provB_chg/libHSprovB-0.1.a provB/; \
	  if hc -fforce-recomp -package-id proofB-0.1 -package-id provB-0.1 -outputdir cliB -c cliB/ExploitB.hs > cliB/fresh.log 2>&1; then exit 1; fi; \
	  grep -Fq '[GHC-94237]' cliB/fresh.log; \
	  grep -Fq "Rebuild ‘ClaimB’" cliB/fresh.log; \
	  if hc -fforce-recomp -package-id passB-0.1 -package-id provB-0.1 -outputdir cliB_fwd -c cliB_fwd/ExploitBFwd.hs > cliB_fwd/fresh.log 2>&1; then exit 1; fi; \
	  grep -Fq '[GHC-94237]' cliB_fwd/fresh.log; \
	  grep -Fq "Rebuild ‘PassB’" cliB_fwd/fresh.log; \
	  if hc -v2 -package-id proofB-0.1 -package-id provB-0.1 --make -no-link -outputdir cliB_inc cliB_inc/ClientB.hs > cliB_inc/stale.log 2>&1; then exit 1; fi; \
	  grep -Fq '[GHC-94237]' cliB_inc/stale.log; \
	  if grep -Fq '[GHC-61689]' cliB_inc/stale.log; then exit 1; fi; \
	  printf 'module ClientB where\nok :: Int\nok = 42\n' > cliB_inc/ClientB.hs; \
	  hc -v2 -package-id proofB-0.1 -package-id provB-0.1 --make -no-link -outputdir cliB_inc cliB_inc/ClientB.hs > cliB_inc/removed.log 2>&1; \
	  cp provB_orig/ProvB.hi provB_orig/ProvB.dyn_hi "provB_orig/libHSprovB-0.1-ghc$$ghc_ver$(dllext)" provB/; \
	  cp provB_chg/libHSprovB-0.1.a provB/; \
	  if hc -fforce-recomp -package-id proofB-0.1 -package-id provB-0.1 -outputdir cliB -c cliB/ExploitB.hs > cliB/static_only.log 2>&1; then exit 1; fi; \
	  grep -Fq '[GHC-94237]' cliB/static_only.log; \
	  \
	  : "=== Hole A: transitive installed callee via ordinary Mid without DependentTypes ==="; \
	  printf 'module ProvA (observeA) where\nobserveA :: Bool -> Bool\nobserveA True = True\nobserveA False = False\n' > provA_orig/ProvA.hs; \
	  printf 'module ProvA (observeA) where\nobserveA :: Bool -> Bool\nobserveA True = False\nobserveA False = False\n' > provA_chg/ProvA.hs; \
	  for dir in provA_orig provA_chg; do \
	    hc -dynamic-too -this-unit-id provA-0.1 -fno-write-if-self-recomp \
	      -fomit-interface-pragmas -fwrite-if-simplified-core -fno-write-source-equations \
	      -outputdir "$$dir" -c "$$dir/ProvA.hs"; \
	    hc_shared -dynamic -shared -package-id "$$base" "$$dir/ProvA.dyn_o" \
	      -o "$$dir/libHSprovA-0.1-ghc$$ghc_ver$(dllext)"; \
	    "$$ar_cmd" rcs "$$dir/libHSprovA-0.1.a" "$$dir/ProvA.o"; \
	    '$(TEST_HC)' --show-iface "$$dir/ProvA.hi" | grep 'ABI hash:' > "$$dir/abi"; \
	  done; \
	  cmp provA_orig/abi provA_chg/abi; \
	  cp provA_orig/ProvA.hi provA_orig/ProvA.dyn_hi "provA_orig/libHSprovA-0.1-ghc$$ghc_ver$(dllext)" provA_orig/libHSprovA-0.1.a provA/; \
	  reg_lib provA ProvA provA "$$base"; \
	  printf 'module MidA (forwardA) where\nimport ProvA (observeA)\nforwardA :: Bool -> Bool\nforwardA x = if (1 :: Int) + 1 == 2 then observeA x else False\n' > midA/MidA.hs; \
	  hc -dynamic-too -package-id provA-0.1 -this-unit-id midA-0.1 -fno-write-if-self-recomp \
	    -fomit-interface-pragmas -fwrite-if-simplified-core -fno-write-source-equations \
	    -outputdir midA -c midA/MidA.hs; \
	  hc_shared -dynamic -shared -package-id "$$base" -package-id provA-0.1 midA/MidA.dyn_o \
	    -o "midA/libHSmidA-0.1-ghc$$ghc_ver$(dllext)"; \
	  "$$ar_cmd" rcs midA/libHSmidA-0.1.a midA/MidA.o; \
	  reg_lib midA MidA midA "$$base provA-0.1"; \
	  printf '{-# LANGUAGE DependentTypes, DataKinds, TypeOperators, GADTs #-}\nmodule ClaimA (claimA) where\nimport Data.Type.Equality ((:~:)(..))\nimport MidA (forwardA (..))\nclaimA :: forall (b :: Bool). (b ~ '\''True) => forwardA b :~: '\''True\nclaimA = Refl\n' > proofA/ClaimA.hs; \
	  hc -dynamic-too -package-id midA-0.1 -this-unit-id proofA-0.1 -fno-write-if-self-recomp -outputdir proofA -c proofA/ClaimA.hs; \
	  '$(TEST_HC)' --show-iface proofA/ClaimA.hi > proofA.iface; \
	  grep -Fq 'MidA.U:forwardA' proofA.iface; \
	  grep -Fq 'ghc.installed-proof-units.v1' proofA.iface; \
	  reg_iface proofA ClaimA proofA "$$base midA-0.1"; \
	  printf 'module PassA (claimA) where\nimport ClaimA (claimA)\n' > passA/PassA.hs; \
	  hc -dynamic-too -package-id proofA-0.1 -this-unit-id passA-0.1 -fno-write-if-self-recomp -outputdir passA -c passA/PassA.hs; \
	  '$(TEST_HC)' --show-iface passA/PassA.hi > passA.iface; \
	  grep -Fq 'ghc.installed-proof-units.v1' passA.iface; \
	  reg_iface passA PassA passA "$$base proofA-0.1"; \
	  cp proofA/ClaimA.hs homeA/ClaimA.hs; \
	  hc -v2 -package-id midA-0.1 --make -no-link -ihomeA -outputdir homeA homeA/ClaimA.hs > homeA/init.log 2>&1; \
	  hc -v2 -package-id midA-0.1 --make -no-link -ihomeA -outputdir homeA homeA/ClaimA.hs > homeA/skip.log 2>&1; \
	  grep -Eq 'Skipping +ClaimA([[:space:]]|$$)' homeA/skip.log; \
	  printf '{-# LANGUAGE DependentTypes, DataKinds, TypeOperators, GADTs, TypeApplications #-}\nmodule ClientA where\nimport Data.Type.Equality ((:~:)(..), sym, trans)\nimport ClaimA (claimA)\nimport MidA (forwardA (..))\ncheck :: '\''True :~: '\''True\ncheck = trans (sym (claimA @'\''True)) (claimA @'\''True)\n' > cliA_inc/ClientA.hs; \
	  hc -v2 -package-id proofA-0.1 -package-id midA-0.1 --make -no-link -outputdir cliA_inc cliA_inc/ClientA.hs > cliA_inc/orig.log 2>&1; \
	  hc -v2 -package-id proofA-0.1 -package-id midA-0.1 --make -no-link -outputdir cliA_inc cliA_inc/ClientA.hs > cliA_inc/skip.log 2>&1; \
	  grep -Eq 'Skipping +ClientA([[:space:]]|$$)' cliA_inc/skip.log; \
	  printf '{-# LANGUAGE DependentTypes, DataKinds, TypeOperators, GADTs, TypeApplications #-}\nmodule ExploitA where\nimport Data.Type.Equality ((:~:)(..), sym, trans)\nimport ClaimA (claimA)\nimport MidA (forwardA (..))\nnowFalse :: forall (b :: Bool). (b ~ '\''True) => forwardA b :~: '\''False\nnowFalse = Refl\nabsurd :: '\''False :~: '\''True\nabsurd = trans (sym (nowFalse @'\''True)) (claimA @'\''True)\n' > cliA/ExploitA.hs; \
	  sed 's/import ClaimA/import PassA/' cliA/ExploitA.hs > cliA_fwd/ExploitAFwd.hs; \
	  cp provA_chg/ProvA.hi provA_chg/ProvA.dyn_hi "provA_chg/libHSprovA-0.1-ghc$$ghc_ver$(dllext)" provA_chg/libHSprovA-0.1.a provA/; \
	  if hc -fforce-recomp -package-id proofA-0.1 -package-id midA-0.1 -outputdir cliA -c cliA/ExploitA.hs > cliA/fresh.log 2>&1; then exit 1; fi; \
	  grep -Fq '[GHC-94237]' cliA/fresh.log; \
	  grep -Fq "Rebuild ‘ClaimA’" cliA/fresh.log; \
	  if hc -fforce-recomp -package-id passA-0.1 -package-id midA-0.1 -outputdir cliA_fwd -c cliA_fwd/ExploitAFwd.hs > cliA_fwd/fresh.log 2>&1; then exit 1; fi; \
	  grep -Fq '[GHC-94237]' cliA_fwd/fresh.log; \
	  grep -Fq "Rebuild ‘PassA’" cliA_fwd/fresh.log; \
	  if hc -v2 -package-id proofA-0.1 -package-id midA-0.1 --make -no-link -outputdir cliA_inc cliA_inc/ClientA.hs > cliA_inc/stale.log 2>&1; then exit 1; fi; \
	  grep -Fq '[GHC-94237]' cliA_inc/stale.log; \
	  if grep -Fq '[GHC-61689]' cliA_inc/stale.log; then exit 1; fi; \
	  if hc -v2 -package-id midA-0.1 --make -no-link -ihomeA -outputdir homeA homeA/ClaimA.hs > homeA/recomp.log 2>&1; then exit 1; fi; \
	  grep -Eq 'Compiling +ClaimA([[:space:]]|$$)' homeA/recomp.log; \
	  grep -Fq '[GHC-83865]' homeA/recomp.log ); \
	rm -rf ce_work

# Replace an installed provider and check which installed proofs stay valid.
# CASE names the change. See definition_hashes/run.sh.
DepDefinitionHash:
	@HC='$(TEST_HC)' HC_OPTS='$(TEST_HC_OPTS) -package-env -' GHC_PKG='$(GHC_PKG)' ./run.sh '$(CASE)'

TOP=../../..
include $(TOP)/mk/boilerplate.mk
include $(TOP)/mk/test.mk
SHELL = /bin/bash

HC_BASE = '$(TEST_HC)' $(TEST_HC_OPTS) -package-env -

.PHONY: NativePromotedUnboxedSumIface
NativePromotedUnboxedSumIface:
	@set -euo pipefail; \
	for opt in 0 2; do \
	  opts="-v0 -XGHC2024 -O$$opt -dcore-lint -dstg-lint -fomit-interface-pragmas -fno-write-if-simplified-core"; \
	  provider="sum-$$opt/provider"; client="sum-$$opt/client"; \
	  mkdir -p "$$provider" "$$client"; \
	  cp promoted-unboxed-sum/Provider.hs "$$provider/"; \
	  ( cd "$$provider" && $(HC_BASE) $(ghcThWayFlags) $$opts --make -no-link Provider.hs ); \
	  cp "$$provider/Provider.hi" promoted-unboxed-sum/{Client,Disabled,Ordinary,OrdinaryRepPoly,RepPoly,Reversed}.hs "$$client/"; \
	  ( cd "$$client"; \
	    $(HC_BASE) $(ghcThWayFlags) $$opts -i -i. -c Client.hs; \
	    $(HC_BASE) $(ghcThWayFlags) $$opts -i -i. -c Ordinary.hs; \
	    if $(HC_BASE) $(ghcThWayFlags) $$opts -i -i. -fno-code -c Disabled.hs > fail.log 2>&1 || \
	       ! grep -Fq 'Promoted unboxed sums require -XDependentTypes.' fail.log; then \
	      cat fail.log; exit 1; \
	    fi; \
	    for spec in Reversed:83865:3 OrdinaryRepPoly:55287:1 RepPoly:25897:1; do \
	      IFS=: read -r name code count <<< "$$spec"; \
	      if $(HC_BASE) $(ghcThWayFlags) $$opts -i -i. -fno-code -c "$$name.hs" > fail.log 2>&1 || \
	         [ "$$(grep -c "\[GHC-$$code\]" fail.log)" -ne "$$count" ]; then \
	        cat fail.log; exit 1; \
	      fi; \
	    done ); \
	done

.PHONY: PatSynInterleaved
PatSynInterleaved:
	@$(HC_BASE) -v0 -O2 -dcore-lint -dstg-lint -c PatSynInterleavedLib.hs
	@$(HC_BASE) -v0 -O2 -dcore-lint -dstg-lint -c PatSynInterleaved.hs
	@$(HC_BASE) -v0 PatSynInterleaved.o PatSynInterleavedLib.o -o patsyn-interleaved
	@./patsyn-interleaved

# GHC writes the byte code of a closed-call dependency to a .gbc file, also
# under -fno-code -fwrite-interface, so a no-change rebuild compiles
# nothing. See Note [Code for closed calls in types] in GHC.Driver.Downsweep.

.PHONY: NativeClosedCallNoCodeObjects HasochismOrderedMerge LateConstructorResult \
        RetainedResultTransport RetainedArrowRecordImport RetainedMixedRecordImport \
        UnpackRetainedTelescope UnpackRetainedWitness \
        NativeRetainedFamilyField NativeSimplifiedCoreHydrate

# Give each client only the provider's interface and object on its import path.
HasochismOrderedMerge: provider = HasochismOrderedList
LateConstructorResult: provider = LateConstructorResultTypes
RetainedResultTransport: provider = RetainedResultTransportTypes
RetainedArrowRecordImport: provider = RetainedArrowRecordTypes
RetainedMixedRecordImport: provider = RetainedMixedRecordTypes
UnpackRetainedTelescope: provider = UnpackRetainedTelescopeProvider
UnpackRetainedTelescope: provider_flags = -Werror=unusable-unpack-pragmas
HasochismOrderedMerge LateConstructorResult RetainedResultTransport RetainedArrowRecordImport \
RetainedMixedRecordImport UnpackRetainedTelescope:
	@set -e; \
	for opt in 0 2; do \
	  mkdir "O$$opt"; \
	  ( cd "O$$opt"; \
	    $(HC_BASE) -v0 -O$$opt -dcore-lint -dstg-lint $(provider_flags) -outputdir . -c ../$(provider).hs; \
	    $(HC_BASE) -v0 -O$$opt -dcore-lint -dstg-lint -outputdir . -i -i. -c ../$@.hs; \
	    $(HC_BASE) -v0 -o client Main.o $(provider).o; \
	    ./client ); \
	done

UnpackRetainedWitness:
	@set -e; \
	for opt in 0 2; do \
	  mkdir "O$$opt"; \
	  ( cd "O$$opt"; \
	    $(HC_BASE) -v0 -O$$opt -funbox-strict-fields -dcore-lint -dstg-lint \
	      -outputdir . -c ../UnpackRetainedWitnessProvider.hs; \
	    $(HC_BASE) -v0 -O$$opt -funbox-strict-fields -dcore-lint -dstg-lint \
	      -outputdir . -c ../UnpackRetainedWitnessLazy.hs; \
	    $(HC_BASE) -v0 -O$$opt -dcore-lint -dstg-lint -package ghc-heap \
	      -outputdir . -i -i. -c ../UnpackRetainedWitness.hs; \
	    $(HC_BASE) -v0 -package ghc-heap -o client Main.o \
	      UnpackRetainedWitnessProvider.o UnpackRetainedWitnessLazy.o; \
	    ./client ); \
	done

# Under -fno-code, a dependency of a closed call gets only byte code, also
# with -fwrite-interface. Only the .hi files go to -hidir.
NativeClosedCallNoCodeObjects:
	@set -euo pipefail; \
	$(HC_BASE) -v0 --make -fno-code -outputdir nc_plain NativeClosedCallDependencyCode.hs; \
	test -z "$$(find . -name '*.o' -o -name '*.dyn_o' -o -name '*.gbc')"; \
	$(HC_BASE) -v0 --make -fno-code -fwrite-interface -outputdir nc_wif NativeClosedCallDependencyCode.hs; \
	test -z "$$(find . -name '*.o' -o -name '*.dyn_o' -o -name '*.dyn_hi')"; \
	test -z "$$(find . -name '*.gbc' -not -path './nc_wif/*')"; \
	test -f nc_wif/NativeClosedCallDependencyCodeProv.hi; \
	test -f nc_wif/NativeClosedCallDependencyCodeProv.gbc; \
	test -f nc_wif/Main.hi; \
	$(HC_BASE) -v1 --make -fno-code -fwrite-interface -outputdir nc_wif NativeClosedCallDependencyCode.hs > nc_wif.log 2>&1; \
	if grep -Fq 'Compiling ' nc_wif.log; then cat nc_wif.log; exit 1; fi; \
	$(HC_BASE) -v0 -O0 --make -no-link -outputdir nc_obj NativeClosedCallDependencyCode.hs; \
	$(HC_BASE) -v1 -O0 --make -no-link -outputdir nc_obj NativeClosedCallDependencyCode.hs > nc_obj.log 2>&1; \
	if grep -Fq 'Compiling ' nc_obj.log; then cat nc_obj.log; exit 1; fi; \
	test -z "$$(find . -maxdepth 1 -name '*.gbc')"

# Compile a native dependent provider with -fno-code -fwrite-if-simplified-core
# at -O0 and -O2, then hydrate bytecode from its .hi file during TH evaluation.
NativeSimplifiedCoreHydrate:
	@set -euo pipefail; \
	for opt in 0 2; do \
	  dir="sc-$$opt"; \
	  mkdir -p "$$dir"; \
	  cp NativeSimplifiedCoreProv.hs NativeSimplifiedCoreTH.hs "$$dir/"; \
	  ( cd "$$dir" && \
	    $(HC_BASE) $(ghcThWayFlags) -v0 -O$$opt -fno-code -fwrite-if-simplified-core -dcore-lint -c NativeSimplifiedCoreProv.hs && \
	    test ! -f NativeSimplifiedCoreProv.o && \
	    test -f NativeSimplifiedCoreProv.hi && \
	    $(HC_BASE) --show-iface NativeSimplifiedCoreProv.hi > iface.txt && \
	    grep -Fq 'extra decls:' iface.txt && \
	    $(HC_BASE) $(ghcThWayFlags) -O0 -fprefer-byte-code -dcore-lint -ddump-if-trace -c NativeSimplifiedCoreTH.hs > th.log 2>&1 && \
	    grep -Fq 'Generating ByteCode for NativeSimplifiedCoreProv' th.log ); \
	done

# The client compiles with only the provider interface on its import path.
NativeRetainedFamilyField:
	@set -e; \
	for opt in 0 2; do \
	  opts="-v0 -XGHC2024 -O$$opt -dcore-lint -dstg-lint -Werror=unusable-unpack-pragmas -fomit-interface-pragmas -fno-write-if-simplified-core"; \
	  mkdir -p "O$$opt/provider" "O$$opt/client"; \
	  ( cd "O$$opt/provider"; $(HC_BASE) $$opts -outputdir . -c ../../NativeRetainedFamilyProvider.hs ); \
	  cp "O$$opt/provider/NativeRetainedFamilyProvider.hi" "O$$opt/client/"; \
	  ( cd "O$$opt/client"; \
	    $(HC_BASE) $$opts -outputdir . -i -i. -c ../../NativeRetainedFamilyField.hs; \
	    $(HC_BASE) -v0 -o client Main.o ../provider/NativeRetainedFamilyProvider.o; \
	    ./client ); \
	done

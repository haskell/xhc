TOP=../../..
include $(TOP)/mk/boilerplate.mk
include $(TOP)/mk/test.mk
SHELL = /bin/bash

HC_BASE = '$(TEST_HC)' $(TEST_HC_OPTS) -package-env -

.PHONY: DepIfaceBinaryMutate DepIfaceGadtFieldsMutate

# Binary interface mutation of a dependent function coercion.
DepIfaceBinaryMutate:
	@set -euo pipefail; \
	libdir="$$('$(TEST_HC)' --print-libdir)"; \
	mkdir -p df_mut; \
	cp NativeDepFunCoMutate.hs df_mut/; \
	$(HC_BASE) $(ghcThWayFlags) -v0 -O1 -package ghc df_mut/NativeDepFunCoMutate.hs -outputdir df_mut -o df_mut/mutate; \
	for comp in 1 2; do \
	  mkdir -p "df_$$comp/client"; \
	  cp NativeDepFunCoProvider.hs "df_$$comp/"; \
	  ( cd "df_$$comp" && $(HC_BASE) -v0 -O1 -fwrite-if-compression=$$comp -c NativeDepFunCoProvider.hs ); \
	  cp "df_$$comp/NativeDepFunCoProvider.hi" NativeDepFunCoClient.hs NativeDepFunCoWire.hs "df_$$comp/client/"; \
	  ( cd "df_$$comp/client" && \
	    $(HC_BASE) -v0 -O1 -i -i. -fomit-interface-pragmas -fno-write-if-simplified-core -ddump-inlinings -c NativeDepFunCoClient.hs > inl.log 2>&1 && \
	    grep -Fq 'Inlining done: NativeDepFunCoProvider.transport' inl.log && \
	    $(HC_BASE) -v0 -O1 -i -i. -c NativeDepFunCoWire.hs && \
	    $(HC_BASE) -v0 -O1 NativeDepFunCoClient.o NativeDepFunCoWire.o ../NativeDepFunCoProvider.o -o run && \
	    test "$$(./run)" = 9 ); \
	done; \
	for mut in role scope; do \
	  mkdir -p "df_$$mut"; \
	  ./df_mut/mutate "$$libdir" "$$mut" df_2/NativeDepFunCoProvider.hi "df_$$mut/NativeDepFunCoProvider.hi"; \
	  cp NativeDepFunCoClient.hs "df_$$mut/"; \
	  ( cd "df_$$mut" && \
	    ! $(HC_BASE) -v0 -O1 -i -i. -fomit-interface-pragmas -fno-write-if-simplified-core -c NativeDepFunCoClient.hs > err.log 2>&1 && \
	    if [ "$$mut" = role ]; then grep -Fq 'Expected nominal evidence.' err.log; else grep -Fq 'Iface id out of scope:' err.log; fi ); \
	done

# Binary interface mutation of legacy GADT fields and warm closed-family
# rule invalidation.
DepIfaceGadtFieldsMutate:
	@set -euo pipefail; \
	libdir="$$('$(TEST_HC)' --print-libdir)"; \
	mkdir -p gf_prov gf_leg gf_read gf_warm; \
	cp PackedVecLibrary.hs NativeNonuniformGadtFieldsProvider.hs gf_prov/; \
	( cd gf_prov && $(HC_BASE) -v0 -O2 -c PackedVecLibrary.hs && $(HC_BASE) -v0 -O2 -DLEGACY_ONLY -outputdir ../gf_leg -c NativeNonuniformGadtFieldsProvider.hs ); \
	cp NativeLegacyGadtFieldsMutate.hs gf_leg/; \
	$(HC_BASE) $(ghcThWayFlags) -v0 -O0 -package ghc gf_leg/NativeLegacyGadtFieldsMutate.hs -outputdir gf_leg -o gf_leg/mutate; \
	cp gf_prov/PackedVecLibrary.hi gf_leg/NativeNonuniformGadtFieldsProvider.hi iface_binary_mutate/LegacyReader.hs gf_read/; \
	( cd gf_read && \
	  $(HC_BASE) -v0 -O2 -i -i. -ddump-inlinings -c LegacyReader.hs > valid.log 2>&1 && \
	  grep -Fq 'Inlining done: NativeNonuniformGadtFieldsProvider.inspectSwap' valid.log ); \
	./gf_leg/mutate "$$libdir" gf_leg/NativeNonuniformGadtFieldsProvider.hi gf_read/NativeNonuniformGadtFieldsProvider.hi; \
	( cd gf_read && ! $(HC_BASE) -v0 -O2 -i -i. -fforce-recomp -c LegacyReader.hs > dup.log 2>&1 && grep -Fq 'Missing or unsupported constructor proof in interface alternative: Next' dup.log ); \
	cp PackedVecLibrary.hs iface_binary_mutate/StepSource.hs iface_binary_mutate/NestedProvider.hs iface_binary_mutate/WarmClientMethod.hs iface_binary_mutate/WarmClientStep.hs gf_warm/; \
	cp gf_prov/PackedVecLibrary.hi gf_prov/PackedVecLibrary.o gf_warm/; \
	cp iface_binary_mutate/WarmRules1.hs gf_warm/WarmRules.hs; \
	( cd gf_warm && \
	  $(HC_BASE) -v1 -O2 --make -no-link WarmClientMethod.hs WarmClientStep.hs > init.log 2>&1 && \
	  $(HC_BASE) -v1 -O2 --make -no-link WarmClientMethod.hs WarmClientStep.hs > noop.log 2>&1 && \
	  ! grep -Fq 'Compiling ' noop.log && \
	  cp ../iface_binary_mutate/WarmRules2.hs WarmRules.hs && \
	  ! $(HC_BASE) -v1 -O2 --make -no-link WarmClientMethod.hs > rej1.log 2>&1 && \
	  grep -Fq '[GHC-83605]' rej1.log && \
	  ! $(HC_BASE) -v1 -O2 --make -no-link WarmClientStep.hs > rej2.log 2>&1 && \
	  grep -Fq '[GHC-83605]' rej2.log )

TOP=../../..
include $(TOP)/mk/boilerplate.mk
include $(TOP)/mk/test.mk

zap_hc = '$(TEST_HC)' $(TEST_HC_OPTS) -v0 -O2 -dcore-lint -dstg-lint

.PHONY: ZappedImportLint
ZappedImportLint:
	mkdir -p writer reader
	$(zap_hc) -fzap-coercions -outputdir writer -c ZapProvider.hs
	'$(TEST_HC)' --show-iface writer/ZapProvider.hi > writer/provider.iface
	grep -Fq '(zapped)' writer/provider.iface
	# Compile the client with only the provider's interface and object code.
	cp writer/ZapProvider.hi writer/ZapProvider.o ZappedImportLint.hs reader/
	cd reader && $(zap_hc) -fno-zap-coercions -fno-worker-wrapper \
	  -fprint-explicit-coercions -ddump-simpl -c ZappedImportLint.hs > consumer.core
	grep -Fq '(zapped)' reader/consumer.core
	$(zap_hc) -o reader/client$(exeext) reader/ZapProvider.o reader/ZappedImportLint.o
	reader/client$(exeext)

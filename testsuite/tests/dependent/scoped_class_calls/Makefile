TOP=../../..
include $(TOP)/mk/boilerplate.mk
include $(TOP)/mk/test.mk

.PHONY: NativeScopedBinary
NativeScopedBinary:
	@'$(TEST_HC)' $(TEST_HC_OPTS) -O0 -dcore-lint -dstg-lint -fomit-interface-pragmas -fno-write-if-simplified-core -c NativeScopedBinaryProvider.hs
	@'$(TEST_HC)' $(TEST_HC_OPTS) -O0 -dcore-lint -dstg-lint -c NativeScopedBinary.hs
	@'$(TEST_HC)' $(filter-out -fforce-recomp,$(TEST_HC_OPTS)) NativeScopedBinary.o NativeScopedBinaryProvider.o -o NativeScopedBinary
	@./NativeScopedBinary
	@if '$(TEST_HC)' $(TEST_HC_OPTS) -fno-code -c NativeScopedBinaryWrong.hs > wrong.log 2>&1 || \
	    [ "$$(grep -c 'GHC-83865' wrong.log)" -ne 2 ]; then cat wrong.log; exit 1; fi

.PHONY: NativeScopedHigher
NativeScopedHigher:
	@'$(TEST_HC)' $(TEST_HC_OPTS) -O0 -dcore-lint -dstg-lint -fomit-interface-pragmas -fno-write-if-simplified-core -c NativeScopedBinaryProvider.hs
	@'$(TEST_HC)' $(TEST_HC_OPTS) -O0 -dcore-lint -dstg-lint -fomit-interface-pragmas -fno-write-if-simplified-core -c NativeScopedHigherProvider.hs
	@'$(TEST_HC)' $(TEST_HC_OPTS) -O0 -dcore-lint -dstg-lint -c NativeScopedHigher.hs
	@'$(TEST_HC)' $(filter-out -fforce-recomp,$(TEST_HC_OPTS)) NativeScopedHigher.o NativeScopedHigherProvider.o NativeScopedBinaryProvider.o -o NativeScopedHigher
	@./NativeScopedHigher

TOP=../../..
include $(TOP)/mk/boilerplate.mk
include $(TOP)/mk/test.mk

.PHONY: ReuseEdits
ReuseEdits:
	./edits/run.sh '$(TEST_HC)' '$(filter-out -rtsopts,$(TEST_HC_OPTS))'

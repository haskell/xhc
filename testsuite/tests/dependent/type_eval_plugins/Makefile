TOP=../../..
include $(TOP)/mk/boilerplate.mk
include $(TOP)/mk/test.mk

.PHONY: TypeEvalPluginCase
TypeEvalPluginCase:
	@bash run.sh '$(TEST_HC)' $(filter-out -fforce-recomp,$(TEST_HC_OPTS)) $(ghcPluginWayFlags)

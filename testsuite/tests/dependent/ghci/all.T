test('T11549', normal, ghci_script, ['T11549.script'])
test('T11786', normal, ghci_script, ['T11786.script'])
test('T14238', normal, ghci_script, ['T14238.script'])
test('NativeGhciModuleScope', extra_files(['GhciScopeDefs.hs']),
     ghci_script, ['NativeGhciModuleScope.script'])
test('NativeGhciLaterCommand', extra_files(['GhciScopeDefs.hs']),
     ghci_script, ['NativeGhciLaterCommand.script'])
test('NativeGhciModuleScopeCallee', extra_files(['GhciScopeDefs.hs']),
     ghci_script, ['NativeGhciModuleScopeCallee.script'])
test('GhciPromptMainStock', extra_files(['GhciStockMain.hs']),
     ghci_script, ['GhciPromptMainStock.script'])
test('NativeBodyExportGhci',
     [extra_files(['../should_compile/NativeBodyExportProv.hs'])],
     ghci_script, ['NativeBodyExportGhci.script'])
test('NativePartialRetainedOpaqueGhci', [extra_files(['../should_fail/NativePartialRetainedOpaque.hs'])], ghci_script, ['NativePartialRetainedOpaqueGhci.script'])
test('RetainedConInfo', extra_files(['RetainedConInfoDefs.hs']), ghci_script, ['RetainedConInfo.script'])
test('InferredRetainedPrint', extra_files(['InferredRetainedPrintDefs.hs']), ghci_script, ['InferredRetainedPrint.script'])
test('ScopedAliasType',
     extra_files(['../should_run/NativeScopedRigidHeaderProvider.hs']),
     ghci_script, ['ScopedAliasType.script'])
test('LogicalBreakpoint',
     extra_files(['LogicalBreakpoint.hs', 'LogicalProofBreakpoint.hs', 'LogicalPartialBreakpoint.hs']),
     ghci_script, ['LogicalBreakpoint.script'])
test('PromptFamInstMultiple',
     [extra_hc_opts('-package ghc-experimental')],
     ghci_script, ['PromptFamInstMultiple.script'])

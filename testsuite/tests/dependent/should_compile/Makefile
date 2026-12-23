TOP=../../..
include $(TOP)/mk/boilerplate.mk
include $(TOP)/mk/test.mk

T13938:
	$(RM) T13938a.hi T13938a.o T13938.hi T13938.o
	'$(TEST_HC)' $(TEST_HC_OPTS) -O -c T13938a.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -O -c T13938.hs

source_call_hc = '$(TEST_HC)' $(TEST_HC_OPTS) -v0 -fno-force-recomp -fomit-interface-pragmas -fno-write-if-simplified-core -i -iinterfaces -outputdir interfaces

NativeSourceCallIface:
	mkdir -p interfaces changed
	$(source_call_hc) -fno-code -fwrite-interface -c ClosedTableLibrary.hs
	$(source_call_hc) -c NativeSourceCallIface.hs
	sed 's/flipBit False = True/flipBit False = False/' ClosedTableLibrary.hs > changed/ClosedTableLibrary.hs
	$(source_call_hc) -fno-code -fwrite-interface -fforce-recomp -c changed/ClosedTableLibrary.hs
	! $(source_call_hc) -c NativeSourceCallIface.hs 2>changed.stderr
	grep -q 'GHC-83865' changed.stderr
	$(source_call_hc) -fno-code -fwrite-interface -c NativeMethodAliases.hs
	$(source_call_hc) -c NativeMethodAliasClient.hs
	sed 's/forward = turn/forward = stay/' NativeMethodAliases.hs > changed/NativeMethodAliases.hs
	$(source_call_hc) -fno-code -fwrite-interface -fforce-recomp -c changed/NativeMethodAliases.hs
	! $(source_call_hc) -c NativeMethodAliasClient.hs 2>changed-method.stderr
	grep -q 'GHC-83865' changed-method.stderr
	grep -q 'forwardProof' changed-method.stderr
	$(source_call_hc) -fno-code -fwrite-interface -c PackedVecLibrary.hs
	$(source_call_hc) -c NativeLiteralClient.hs
	$(source_call_hc) -c RetainedSumOperator.hs
	sed 's/foreach (y :: Nat) -> Vec Bool (x P.+ y)/foreach (y :: Bool) -> Vec Bool (x P.+ y)/' RetainedSumOperator.hs > changed/RetainedSumOperator.hs
	! $(source_call_hc) -fforce-recomp -c changed/RetainedSumOperator.hs 2>wrong-source-operator.stderr
	grep -q 'GHC-83865' wrong-source-operator.stderr
	sed 's/(2 :: Nat)/(2 :: Integer)/' NativeLiteralClient.hs > changed/NativeLiteralClient.hs
	! $(source_call_hc) -fforce-recomp -c changed/NativeLiteralClient.hs 2>wrong-annotation.stderr
	grep -q 'cannot use the cast required for this argument as a retained index' wrong-annotation.stderr
	sed 's/fromInteger 3/fromInteger 2/' NativeLiteralClient.hs > changed/NativeLiteralClient.hs
	! $(source_call_hc) -fforce-recomp -c changed/NativeLiteralClient.hs 2>wrong-conversion.stderr
	grep -q 'GHC-83865' wrong-conversion.stderr
	grep -q 'threeConverted' wrong-conversion.stderr
	sed 's/n == 0 = Z/n == 0 = S Z/' PackedVecLibrary.hs > changed/PackedVecLibrary.hs
	$(source_call_hc) -fno-code -fwrite-interface -fforce-recomp -c changed/PackedVecLibrary.hs
	! $(source_call_hc) -c NativeLiteralClient.hs 2>changed-literal.stderr
	grep -q 'has no checked zero and successor equations' changed-literal.stderr
	grep -q 'twoAnnotated' changed-literal.stderr

dep_iface_hc = '$(TEST_HC)' $(TEST_HC_OPTS) -v0 -fomit-interface-pragmas -fno-write-if-simplified-core

DepIfaceSerialization:
	mkdir -p with_eqns no_closures without_eqns
	$(dep_iface_hc) -XDependentTypes -fwrite-source-equations -fexpose-all-unfoldings -outputdir with_eqns -c DepIfaceSerialization.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) --show-iface with_eqns/DepIfaceSerialization.hi > with_eqns.iface
	grep -Fq 'SourceTable T:flipBit' with_eqns.iface
	grep -Fq 'FinalCoreSourceTable T:monus' with_eqns.iface
	grep -Fq 'CheckedClosureSourceTable T:renameExpr [extendName]' with_eqns.iface
	grep -Fq 'CheckedClosureSourceTable T:replace' with_eqns.iface
	$(dep_iface_hc) -i -iwith_eqns -outputdir with_eqns -fno-code -c DepIfaceSerializationClient.hs
	$(dep_iface_hc) -XDependentTypes -fno-write-source-equations -fexpose-all-unfoldings -outputdir no_closures -c DepIfaceSerialization.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) --show-iface no_closures/DepIfaceSerialization.hi > no_closures.iface
	! grep -Fq 'CheckedClosureSourceTable' no_closures.iface
	sed '4,8s/ (\.\.)//g' DepIfaceSerialization.hs > without_eqns/DepIfaceSerialization.hs
	$(dep_iface_hc) -XNoDependentTypes -fno-write-source-equations -outputdir without_eqns -c without_eqns/DepIfaceSerialization.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) --show-iface without_eqns/DepIfaceSerialization.hi > without_eqns.iface
	! grep -Eq '  SourceTable |CheckedClosureSourceTable' without_eqns.iface
	! $(dep_iface_hc) -i -iwithout_eqns -outputdir without_eqns -fno-code -c DepIfaceSerializationClient.hs 2>without_eqns.stderr
	grep -q 'GHC-83865' without_eqns.stderr
	mkdir -p nocode_eqns
	$(dep_iface_hc) -XDependentTypes -fwrite-source-equations -fno-code -fwrite-interface -outputdir nocode_eqns -c DepIfaceSerialization.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) --show-iface nocode_eqns/DepIfaceSerialization.hi > nocode_eqns.iface
	grep -Fq 'SourceTable T:flipBit' nocode_eqns.iface
	grep -Fq 'FinalCoreSourceTable T:monus' nocode_eqns.iface
	grep -Fq 'CheckedClosureSourceTable T:renameExpr [extendName]' nocode_eqns.iface
	grep -Fq 'CheckedClosureSourceTable T:replace' nocode_eqns.iface
	$(dep_iface_hc) -i -inocode_eqns -outputdir nocode_eqns -fno-code -c DepIfaceSerializationClient.hs

totality_iface_hc = '$(TEST_HC)' $(TEST_HC_OPTS) -v0 -fforce-recomp

# See Note [Totality verdicts in interfaces] in GHC.Tc.Gen.Totality.
NativeTotalityIface:
	mkdir -p dt nodt nocode rev plain plainf
	$(totality_iface_hc) -fwrite-totality -outputdir dt -c NativeTotalityIface.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) --show-iface dt/NativeTotalityIface.hi > dt.iface
	grep -Fq 'Totality: total' dt.iface
	grep -Fq 'Totality: unknown (no-decrease' dt.iface
	grep -Fq 'Totality: unknown (missing-cases)' dt.iface
	$(totality_iface_hc) -i -idt -outputdir dt -c NativeTotalityIfaceClient.hs
	$(totality_iface_hc) -outputdir nodt -c NativeTotalityIface.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) --show-iface nodt/NativeTotalityIface.hi > nodt.iface
	! grep -Fq 'Totality:' nodt.iface
	$(totality_iface_hc) -fwrite-totality -fno-write-totality -outputdir nodt -c NativeTotalityIface.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) --show-iface nodt/NativeTotalityIface.hi > nodt2.iface
	! grep -Fq 'Totality:' nodt2.iface
	$(totality_iface_hc) -fwrite-totality -fno-code -fwrite-interface -outputdir nocode -c NativeTotalityIface.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) --show-iface nocode/NativeTotalityIface.hi > nocode.iface
	grep -Fq 'Totality: unknown (missing-cases)' nocode.iface
	$(totality_iface_hc) -fwrite-totality -dinitial-unique=16777215 -dunique-increment=-1 -outputdir rev -c NativeTotalityIface.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) --show-iface rev/NativeTotalityIface.hi > rev.iface
	grep -F 'Totality:' dt.iface > dt.totality
	grep -F 'Totality:' rev.iface > rev.totality
	cmp dt.totality rev.totality
	$(totality_iface_hc) -outputdir plain -c NativeTotalityIfacePlain.hs
	cp plain/NativeTotalityIfacePlain.hi plain.hi
	$(totality_iface_hc) -Wnon-total -outputdir plain -c NativeTotalityIfacePlain.hs 2>/dev/null
	cmp plain.hi plain/NativeTotalityIfacePlain.hi
	'$(TEST_HC)' $(TEST_HC_OPTS) --show-iface plain/NativeTotalityIfacePlain.hi > plain.iface
	! grep -Fq 'Totality:' plain.iface
	$(totality_iface_hc) -fwrite-totality -outputdir plainf -c NativeTotalityIfacePlain.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) --show-iface plainf/NativeTotalityIfacePlain.hi > plainf.iface
	grep -Fq 'Totality: total' plainf.iface

TotalityThreadPreserver:
	set -e; for opt in O0 O2; do \
	  mkdir -p $$opt; \
	  $(totality_iface_hc) -$$opt -fwrite-totality -dcore-lint -dstg-lint \
	    -outputdir $$opt -c TotalityThreadPreserver.hs; \
	  '$(TEST_HC)' $(TEST_HC_OPTS) --show-iface $$opt/TotalityThreadPreserver.hi > $$opt/iface; \
	  awk '/^  [^ ]+ ::/{name=$$1} /^  Totality:/{print name, substr($$0, 13)}' \
	    $$opt/iface > $$opt/verdicts; \
	  grep -Fxq 'peel total' $$opt/verdicts || { cat $$opt/verdicts; exit 1; }; \
	  grep -Fxq 'permute total' $$opt/verdicts; \
	  grep -Fxq 'rankedPeel total' $$opt/verdicts || { cat $$opt/verdicts; exit 1; }; \
	  grep -Fxq 'rankedAgain total' $$opt/verdicts; \
	  grep -Fxq 'badPeel unknown (too-many-graphs)' $$opt/verdicts; \
	  grep -Fxq 'badPermute unknown (too-many-graphs)' $$opt/verdicts; \
	  grep -Eq '^castLike unknown \(no-decrease ' $$opt/verdicts; \
	  grep -Eq '^checkKind unknown \(no-decrease ' $$opt/verdicts; \
	done

# A client recompiles when the verdict of an imported function changes.
# See Note [Totality verdicts in interfaces] in GHC.Tc.Gen.Totality.
NativeTotalityRecomp:
	mkdir -p recomp_tot
	cp NativeTotalityRecomp.hs recomp_tot/NativeTotalityRecomp.hs
	cp NativeTotalityRecompProvA.hs recomp_tot/NativeTotalityRecompProv.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -v0 --make -i -irecomp_tot -outputdir recomp_tot recomp_tot/NativeTotalityRecomp.hs 2> first.stderr
	! grep -Fq 'GHC-92842' first.stderr
	cp NativeTotalityRecompProvB.hs recomp_tot/NativeTotalityRecompProv.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -v0 --make -i -irecomp_tot -outputdir recomp_tot recomp_tot/NativeTotalityRecomp.hs 2> second.stderr
	grep -Fq 'which is not total (missing cases)' second.stderr

body_recomp_hc = '$(TEST_HC)' $(TEST_HC_OPTS) -v0 -fno-force-recomp --make -i -irecomp -outputdir recomp

# See Note [Exporting function bodies] in GHC.Tc.Gen.SourceTable.
NativeBodyExportRecomp:
	mkdir -p recomp
	cp NativeBodyExportReexport.hs NativeBodyExportRecompClient.hs recomp/
	sed 's/pr (..), half, notB/pr (..), half (..), notB/' NativeBodyExportProv.hs > recomp/NativeBodyExportProv.hs
	$(body_recomp_hc) recomp/NativeBodyExportRecompClient.hs
	cp NativeBodyExportProv.hs recomp/NativeBodyExportProv.hs
	! $(body_recomp_hc) recomp/NativeBodyExportRecompClient.hs 2>recomp.stderr
	grep -q 'GHC-83865' recomp.stderr
	sed 's/pr (..), half, notB/pr (..), half (..), notB/' NativeBodyExportProv.hs > recomp/NativeBodyExportProv.hs
	$(body_recomp_hc) recomp/NativeBodyExportRecompClient.hs

# -ddump-minimal-imports keeps (..) on a function whose body a type uses.
# See Note [Exporting function bodies] in GHC.Tc.Gen.SourceTable.
NativeBodyImportMinimal:
	'$(TEST_HC)' $(TEST_HC_OPTS) -v0 --make -Wno-missing-body-imports -ddump-minimal-imports NativeBodyImportWarn.hs
	grep -qE 'pr ?[(][.][.][)]' NativeBodyImportWarn.imports

# A module without -XDependentTypes writes no source tables, unless
# -fwrite-source-equations is given. A body edit at -O0 keeps the ABI hash.
# See Note [Exporting function bodies] in GHC.Tc.Gen.SourceTable.
nondt_iface_hc = '$(TEST_HC)' $(TEST_HC_OPTS) -v0 -O0 -fno-write-if-simplified-core

NonDTInterfaceTables:
	mkdir -p plain opted edited
	$(nondt_iface_hc) -outputdir plain -c NonDTInterfaceTables.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) --show-iface plain/NonDTInterfaceTables.hi > plain.iface
	! grep -E 'family T:|axiom D:T:|SourceTable|source-table-locations' plain.iface
	$(nondt_iface_hc) -fwrite-source-equations -outputdir opted -c NonDTInterfaceTables.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) --show-iface opted/NonDTInterfaceTables.hi > opted.iface
	grep -q 'family T:swapP' opted.iface
	grep -q 'source-table-locations' opted.iface
	sed -e 's/^notP True = False$$/notP True = True/' -e 's/^appL (x : xs) ys = x : appL xs ys$$/appL (x : xs) ys = appL xs (x : ys)/' NonDTInterfaceTables.hs > edited/NonDTInterfaceTables.hs
	! cmp -s NonDTInterfaceTables.hs edited/NonDTInterfaceTables.hs
	$(nondt_iface_hc) -outputdir edited -c edited/NonDTInterfaceTables.hs
	grep 'ABI hash' plain.iface > plain.abi
	'$(TEST_HC)' $(TEST_HC_OPTS) --show-iface edited/NonDTInterfaceTables.hi | grep 'ABI hash' > edited.abi
	cmp plain.abi edited.abi

# A dependent module whose interface refers to the table of (&&). A later
# session reads that interface: the interface of GHC.Internal.Classes does not
# declare the table, so GHC builds it again from the Core of (&&).
# See Note [Source tables of imported functions] in GHC.Tc.Gen.ImportedTable.
ImportedSourceTablesIface:
	'$(TEST_HC)' $(TEST_HC_OPTS) -v0 -O0 -c imported_tables/ImportedLemma.hs -iimported_tables
	'$(TEST_HC)' $(TEST_HC_OPTS) -v0 -O0 -c imported_tables/ImportedLemmaClient.hs -iimported_tables
	'$(TEST_HC)' $(TEST_HC_OPTS) --show-iface imported_tables/ImportedLemma.hi | grep -q 'GHC.Internal.Classes.T:&&'

# On-demand certification must keep the selector available as an ordinary value.
ImportedRecordSelector:
	mkdir -p provider client
	'$(TEST_HC)' $(TEST_HC_OPTS) -v0 -O2 -fno-write-source-equations -fno-write-if-simplified-core -fno-omit-interface-pragmas -dcore-lint -dstg-lint -outputdir provider -c imported_record_selector/Provider.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) --show-iface provider/Provider.hi > provider.iface
	grep -Fq 'RecSel Left Plain' provider.iface
	sed -n '/^  field ::/,/^  spare ::/p' provider.iface | grep -Fq 'Unfolding: Core:'
	! grep -Fq 'T:field' provider.iface
	cp imported_record_selector/Client.hs client/
	cd client && '$(TEST_HC)' $(TEST_HC_OPTS) -v0 -O0 -i -i../provider -dcore-lint -dstg-lint -c Client.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) --show-iface client/Client.hi > client.iface
	grep -Fq 'SourceTable T:wrapped' client.iface
	grep -Fq 'Just (Provider.T:field' client.iface

well_founded_hc = '$(TEST_HC)' $(TEST_HC_OPTS) $(ghcThWayFlags) -v0 -fforce-recomp -fwrite-totality -ferase-total-proofs -Werror=non-total

TotalityWellFoundedClosed:
	mkdir -p library wrong
	sed 's/ :~: Succ (Succ Zero)$$/ :~: Succ (Succ (Succ Zero))/' TotalityWellFoundedClosed.hs > wrong/TotalityWellFoundedClosed.hs
	set -e; for opt in 0 2; do \
	  $(well_founded_hc) -O$$opt -outputdir library -c TotalityWellFoundedClosedProofs.hs; \
	  $(well_founded_hc) -O$$opt -i -ilibrary -c TotalityWellFoundedClosed.hs; \
	  (cd wrong && ! $(well_founded_hc) -O$$opt -i -i../library -c TotalityWellFoundedClosed.hs 2> wrong.stderr); \
	  grep -q 'GHC-83865' wrong/wrong.stderr; \
	done

# A dependent module builds the table of a function of a home module from its
# unfolding, in --make mode and in one-shot mode. A change to the body
# recompiles the client.
# See Note [Source tables of imported functions] in GHC.Tc.Gen.ImportedTable.
ImportedHomeTables:
	mkdir -p make oneshot
	cp imported_home/*.hs make/
	cp imported_home/*.hs oneshot/
	cd make && '$(TEST_HC)' $(TEST_HC_OPTS) -v0 --make -no-link HomeClient.hs
	cd oneshot && '$(TEST_HC)' $(TEST_HC_OPTS) -v0 -c HomeProvider.hs && '$(TEST_HC)' $(TEST_HC_OPTS) -v0 -c HomeClient.hs
	sed -i 's/^flipB True = False$$/flipB True = True/' make/HomeProvider.hs
	cd make && ! '$(TEST_HC)' $(TEST_HC_OPTS) -v0 --make -no-link HomeClient.hs > err.log 2>&1
	grep -q 'GHC-83865' make/err.log

O0DepDropUnfoldings:
	'$(TEST_HC)' $(TEST_HC_OPTS) -v0 -O0 -fexpose-all-unfoldings -fno-ignore-interface-pragmas -fno-omit-interface-pragmas -dcore-lint -ddebug-output -c O0DepDropUnfoldings.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) --show-iface O0DepDropUnfoldings.hi > o0.iface
	awk '/^  f ::/,/^  g ::/' o0.iface | grep -q 'Unfolding: Core:'
	awk '/^  g ::/,/^Warnings:/' o0.iface | grep -q 'Unfolding: Core:'
	awk '/^  \$$fEqT_\$$c\/= ::/,/^[[:xdigit:]]+$$/' o0.iface | grep -q 'Unfolding: Core: StableUser'

optimized_equations_hc = '$(TEST_HC)' $(TEST_HC_OPTS) -v0 -dcore-lint -dstg-lint

# Give the client only the compiled provider.
OptimizedSourceEquationsO0 OptimizedSourceEquationsO2: OptimizedSourceEquations%:
	mkdir -p provider client
	$(optimized_equations_hc) -$* -outputdir provider -c OptimizedSourceEqProvider.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) --show-iface provider/OptimizedSourceEqProvider.hi > provider.iface
	grep -Fq 'axiom D:T:tag ::' provider.iface
	grep -Fq 'axiom D:T:singleton ::' provider.iface
	cp OptimizedSourceEquations.hs client/
	cd client && $(optimized_equations_hc) -O0 -i -i../provider -c OptimizedSourceEquations.hs
	sed 's/\[tag f\]/[f]/' OptimizedSourceEquations.hs > client/OptimizedSourceEquations.hs
	cd client && ! $(optimized_equations_hc) -O0 -i -i../provider -fforce-recomp -c OptimizedSourceEquations.hs > wrong.stderr 2>&1
	grep -q 'GHC-83865' client/wrong.stderr

OptimizedSourceEquationsRule:
	mkdir -p provider client
	$(optimized_equations_hc) -O2 -DCHANGE_TAG -ddump-rule-firings -outputdir provider -c OptimizedSourceEqProvider.hs > provider.rules
	grep -Fq 'Rule fired: tag/changed' provider.rules
	'$(TEST_HC)' $(TEST_HC_OPTS) --show-iface provider/OptimizedSourceEqProvider.hi > provider.iface
	! grep -Fq 'axiom D:T:singleton ::' provider.iface
	cp OptimizedSourceEquations.hs client/
	cd client && ! $(optimized_equations_hc) -O0 -i -i../provider -c OptimizedSourceEquations.hs > changed.stderr 2>&1
	grep -q 'GHC-83605' client/changed.stderr

# At -O1 and -O2 the simplifier floats a constant branch of `size` to a
# top-level binding. The interface must still have the source table.
IndexedFloatedConstant:
	for o in -O1 -O2; do \
	  '$(TEST_HC)' $(TEST_HC_OPTS) -v0 -fforce-recomp $$o -dcore-lint -c IndexedFloatedConstant.hs && \
	  '$(TEST_HC)' $(TEST_HC_OPTS) --show-iface IndexedFloatedConstant.hi | grep -Fq 'type family T:size' || exit 1; \
	done

# Check that an unrelated RULES pragma does not withdraw FinalCoreSourceTable
# equations under -O0 -fno-code -fwrite-interface, while a rule targeting the
# source-table binding itself still withdraws its table.
UnrelatedRulesFinalCoreSourceTableNoCode:
	mkdir -p ok bad
	'$(TEST_HC)' $(TEST_HC_OPTS) -v0 -O0 -fno-code -fwrite-interface -outputdir ok -c UnrelatedRulesFinalCoreSourceTableProv.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) --show-iface ok/UnrelatedRulesFinalCoreSourceTableProv.hi | grep -Fq 'FinalCoreSourceTable T:appendVec'
	'$(TEST_HC)' $(TEST_HC_OPTS) -v0 -O0 -fno-code -i -iok -c UnrelatedRulesFinalCoreSourceTable.hs
	sed 's/negate (helper x) = negate x - 1/appendVec VNil x = x/' UnrelatedRulesFinalCoreSourceTableProv.hs > bad/UnrelatedRulesFinalCoreSourceTableProv.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -v0 -Wno-inline-rule-shadowing -O0 -fno-code -fwrite-interface -outputdir bad -c bad/UnrelatedRulesFinalCoreSourceTableProv.hs
	! '$(TEST_HC)' $(TEST_HC_OPTS) --show-iface bad/UnrelatedRulesFinalCoreSourceTableProv.hi | grep -Fq 'T:appendVec'

# Check that computational method and superclass slots of a dependent class
# inline and specialise across modules via synthesised ClassOp auto-rules
# while dependent law slots stay unexposed.
DependentClassOpInline:
	mkdir -p prov client
	'$(TEST_HC)' $(TEST_HC_OPTS) -v0 -O2 -dcore-lint -dstg-lint -dcmm-lint -outputdir prov -c DependentClassOpInlineProv.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) --show-iface prov/DependentClassOpInlineProv.hi > prov.iface
	grep -Fq '"ClassOp stepAdd' prov.iface
	grep -Fq '"ClassOp baseTag' prov.iface
	grep -Fq '"ClassOp $$p1LawfulStep' prov.iface
	! grep -Fq '"ClassOp stepLaw' prov.iface
	! grep -Fq '"ClassOp baseLaw' prov.iface
	'$(TEST_HC)' $(TEST_HC_OPTS) -v0 -O2 -dcore-lint -dstg-lint -dcmm-lint -ddump-simpl -dsuppress-uniques -i -iprov -c DependentClassOpInline.hs > client.simpl
	! grep -Eq '\b(stepAdd|baseTag|\$fLawfulStep|\$fBaseStep)\b' client.simpl

# Check that -ferase-total-proofs erases proven-total proof calls and
# cascading combinators in Core (not only in CoreToStg), while retaining
# calls with unknown proof variables and respecting -fno-erase-total-proofs.
TotalityEraseProofCore:
	mkdir -p prov
	'$(TEST_HC)' $(TEST_HC_OPTS) -v0 -O1 -fwrite-totality -dcore-lint -dstg-lint -dcmm-lint -outputdir prov -c TotalityEraseProofCoreProv.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -v0 -O1 -ferase-total-proofs -dcore-lint -dstg-lint -dcmm-lint -ddump-simpl -dsuppress-uniques -fforce-recomp -i -iprov -c TotalityEraseProofCore.hs > erased.simpl
	! grep -Fq 'plusZeroR' erased.simpl
	! grep -Fq 'symZeroR' erased.simpl
	grep -Fq 'symEq' erased.simpl
	'$(TEST_HC)' $(TEST_HC_OPTS) -v0 -O1 -fno-erase-total-proofs -dcore-lint -dstg-lint -dcmm-lint -ddump-simpl -dsuppress-uniques -fforce-recomp -i -iprov -c TotalityEraseProofCore.hs > kept.simpl
	grep -Fq 'plusZeroR' kept.simpl
	grep -Fq 'symZeroR' kept.simpl

# Check that known-constructor retained cases fold in Simplifier and SimpleOpt
# without introducing UnivCo.
NativeKnownConRetainedFold:
	'$(TEST_HC)' $(TEST_HC_OPTS) -v0 -O2 -fno-erase-total-proofs -fno-zap-coercions -dcore-lint -dstg-lint -dcmm-lint -ddump-simpl -dsuppress-uniques -dsuppress-module-prefixes -fforce-recomp -c NativeKnownConRetainedFold.hs > folded.simpl
	! grep -Fq 'Univ(' folded.simpl
	! grep -Fq 'case S ' folded.simpl
	! grep -Fq 'case Z ' folded.simpl

# Check that SpecConstr specializes and unrolls small closed static foreach
# indices (plusZero3 and repVec3) to Refl / VCons without UnivCo.
NativeSpecConstrStaticIndex:
	'$(TEST_HC)' $(TEST_HC_OPTS) -v0 -O2 -fno-erase-total-proofs -fno-zap-coercions -dcore-lint -dstg-lint -dcmm-lint -ddump-simpl -dsuppress-uniques -dsuppress-module-prefixes -fforce-recomp -c NativeSpecConstrStaticIndex.hs > spec.simpl
	! grep -Fq 'Univ(' spec.simpl
	! grep -Fq 'plusZero3 = plusZero' spec.simpl
	! grep -Fq 'repVec @Int' spec.simpl

# Check that worker/wrapper promotes dead foreach indices to erased TyVars
# without introducing UnivCo, and that CoreToStg prunes impossible alternatives
# implied by enclosing nominal CoVars.
NativeDeadForeachAndTagPrune:
	'$(TEST_HC)' $(TEST_HC_OPTS) -v0 -O2 -fno-erase-total-proofs -fno-zap-coercions -dcore-lint -dstg-lint -dcmm-lint -ddump-simpl -dsuppress-uniques -dsuppress-module-prefixes -fforce-recomp -c NativeDeadForeachAndTagPrune.hs > dead_prune.simpl
	! grep -Fq 'Univ(' dead_prune.simpl
	grep -Fq '$$wheadVecDep' dead_prune.simpl
	grep -Fq '$$wloopDeadIdx' dead_prune.simpl
	grep -Fq '$$wloopGrow' dead_prune.simpl
	grep -Fq '$$wloopRetainedVec' dead_prune.simpl
	'$(TEST_HC)' $(TEST_HC_OPTS) -v0 -O2 -fno-erase-total-proofs -fno-zap-coercions -dcore-lint -dstg-lint -dcmm-lint -ddump-stg-final -dsuppress-uniques -dsuppress-module-prefixes -fforce-recomp -c NativeDeadForeachAndTagPrune.hs > dead_prune.stg
	awk '/^\$$wtailSumDep /{p=1} /^tailSumDep /{p=0} p' dead_prune.stg > tail_sum.stg
	grep -Fq 'S ' tail_sum.stg
	! grep -Fq 'Z ->' tail_sum.stg
	! grep -Fq 'patError' tail_sum.stg

# Check that worker/wrapper drops promoted foreach TyVars that become completely
# unreferenced after CPR unboxing or absent-argument elimination, while keeping
# referenced promoted TyVars intact.
NativeWorkWrapDropDeadPromoted:
	'$(TEST_HC)' $(TEST_HC_OPTS) -v0 -O2 -fno-erase-total-proofs -fno-zap-coercions -dcore-lint -dstg-lint -dcmm-lint -ddump-simpl -dsuppress-uniques -dsuppress-module-prefixes -fforce-recomp -c NativeWorkWrapDropDeadPromoted.hs > drop_prom.simpl
	! grep -Fq 'Univ(' drop_prom.simpl
	awk '/^\$$windexed /{p=1} /^\[/{if(p) exit} p' drop_prom.simpl > w_indexed.sig
	grep -Fq '(# #)' w_indexed.sig
	! grep -Fq 'Integer' w_indexed.sig
	awk '/^\$$wbranchIndexed /{p=1} /^\[/{if(p) exit} p' drop_prom.simpl > w_branch.sig
	grep -Fq '(# #)' w_branch.sig
	! grep -Fq 'Integer' w_branch.sig
	awk '/^\$$wonlyForeachProxy /{p=1} /^\[/{if(p) exit} p' drop_prom.simpl > w_only.sig
	grep -Fq '(# #) -> (# #)' w_only.sig
	! grep -Fq 'Integer' w_only.sig
	awk '/^\$$wnewtypeWrapIndexed /{p=1} /^\[/{if(p) exit} p' drop_prom.simpl > w_newtype.sig
	grep -Fq '(# #)' w_newtype.sig
	! grep -Fq 'Integer' w_newtype.sig
	awk '/^\$$wdropProxyBool /{p=1} /^\[/{if(p) exit} p' drop_prom.simpl > w_drop_proxy.sig
	grep -Fq 'Bool -> Bool' w_drop_proxy.sig
	! grep -Fq 'Nat' w_drop_proxy.sig
	awk '/^\$$winlinableCaseIndexed /{p=1} /^\[/{if(p) exit} p' drop_prom.simpl > w_inl_case.sig
	grep -Fq '(# #)' w_inl_case.sig
	! grep -Fq 'Integer' w_inl_case.sig
	awk '/^\$$winlinableGuardedIndexed /{p=1} /^\[/{if(p) exit} p' drop_prom.simpl > w_inl_guard.sig
	grep -Fq '(# #)' w_inl_guard.sig
	awk '/^\$$wrecMixed /{p=1} /^\[/{if(p) exit} p' drop_prom.simpl > w_rec_mixed.sig
	grep -Fq 'RVec Int' w_rec_mixed.sig
	test "$$(grep -o ':: Nat' w_rec_mixed.sig | wc -l)" -eq 1
	awk '/^\$$wrecGrowMixed /{p=1} /^\[/{if(p) exit} p' drop_prom.simpl > w_rec_grow.sig
	grep -Fq 'RVec Int' w_rec_grow.sig
	test "$$(grep -o ':: Nat' w_rec_grow.sig | wc -l)" -eq 1
	awk '/^\$$wrecSwapKeep /{p=1} /^\[/{if(p) exit} p' drop_prom.simpl > w_rec_swap.sig
	grep -Fq 'RVec Int' w_rec_swap.sig
	test "$$(grep -o ':: Nat' w_rec_swap.sig | wc -l)" -eq 2
	awk '/^\$$wkeepLivePromoted /{p=1} /^\[/{if(p) exit} p' drop_prom.simpl > w_keep_live.sig
	grep -Fq ':: Nat' w_keep_live.sig

opaque_promoted_hc = '$(TEST_HC)' $(TEST_HC_OPTS) -package-env - -i -v0 -O2 -dcore-lint -dstg-lint

.PHONY: OpaquePromotedCtorIface
OpaquePromotedCtorIface:
	mkdir -p reordered written-order provider
	cp OpaquePromotedCtorIfaceDefs.hs provider/
	$(opaque_promoted_hc) -outputdir reordered -c provider/OpaquePromotedCtorIfaceDefs.hs
	$(opaque_promoted_hc) -DWRITTEN_ORDER -outputdir written-order -c provider/OpaquePromotedCtorIfaceDefs.hs
	mv provider/OpaquePromotedCtorIfaceDefs.hs provider/OpaquePromotedCtorIfaceDefs.hidden
	$(opaque_promoted_hc) -ireordered -outputdir reordered -ddump-inlinings -c OpaquePromotedCtorIface.hs > reordered/inlinings
	$(opaque_promoted_hc) -iwritten-order -outputdir written-order -ddump-inlinings -c OpaquePromotedCtorIface.hs > written-order/inlinings
	grep -Fq 'Inlining done: OpaquePromotedCtorIfaceDefs.criticalPair' reordered/inlinings
	grep -Fq 'Inlining done: OpaquePromotedCtorIfaceDefs.criticalPair' written-order/inlinings

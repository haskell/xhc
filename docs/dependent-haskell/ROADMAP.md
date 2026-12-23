# Dependent Haskell roadmap status

This page gives the status of this GHC fork against the
[Dependent Haskell roadmap](https://ghc.serokell.io/dh) of Serokell. The
roadmap has 56 cards. The fork statuses below describe source coverage as
of 2026-12-11. Native release qualification and upstream acceptance have
their own criteria.

The fork uses these design sources, in this order:

1. [GHC Proposal #378](https://github.com/ghc-proposals/ghc-proposals/blob/master/proposals/0378-dependent-type-design.rst)
   (*Design for Dependent Types*).
2. Other accepted GHC proposals.
3. Eisenberg's PhD thesis (2016) and the ICFP 2017 specification paper.
4. Agda.

[PROPOSAL-378.md](PROPOSAL-378.md) compares the fork with Proposal #378 and
its companion proposals.
[IMPLEMENTATION-NOTES.md](IMPLEMENTATION-NOTES.md) records the deviations.
[LIMITATIONS.md](LIMITATIONS.md) lists the known limitations.

## Legend

- **Upstream status** is the status on the roadmap page: Completed,
  Accepted (a proposal waits for implementation) or Pending.
- **Fork status**:
  - **Implemented**: the example of the card, or the nearest form, works.
    When the card computes in types, GHC also rejects a wrong result.
  - **Partial**: some forms work and some do not. The note gives the main
    gap.
  - **Not implemented**: GHC rejects the example of the card.
  - **Upstream completed**: upstream GHC completed the card. The fork keeps
    it. A check of the example found no regression.
- An aggregate card has subtasks. It is Implemented only when all its
  subtasks are Implemented.
- **Evidence**: a name in backquotes is a test in `testsuite/tests`. The
  dependent tests are in `testsuite/tests/dependent`, including a card-by-card
  regression suite in `testsuite/tests/dependent/roadmap`. An entry such as
  L3 is in [LIMITATIONS.md](LIMITATIONS.md). An entry such as C1 or E3 is in
  [IMPLEMENTATION-NOTES.md](IMPLEMENTATION-NOTES.md).

Summary: of the 31 cards that upstream does not mark completed, 26 are
Implemented, 5 are Partial and 0 are Not implemented. The other 25 cards are
Upstream completed.

## Status

| Card | Upstream status | Fork status | Note | Evidence |
| --- | --- | --- | --- | --- |
| [Dependent Haskell](https://ghc.serokell.io/dh#dependent-haskell) | Pending | Partial | Aggregate. The card example `index :: foreach (xs :: List a) -> Fin (length xs) -> a` works with a static list and a run-time list. | `NativeUserGuideSnippets`, `NativeProposal378Quantifiers`, `RoadmapDependentHaskell` |
| [Dependent retained quantifiers](https://ghc.serokell.io/dh#dependent-retained-quantifiers) | Pending | Implemented | Aggregate of dependent products and dependent sums. | See the subtasks |
| [Dependent products](https://ghc.serokell.io/dh#dependent-products) | Pending | Implemented | `foreach` arguments, dependent matches (including multi-index GADT branches and strict fields), `foreach` callbacks, and calls of functions without checked equations as retained arguments (`U:f`) work. Ordinary fields support `UNPACK`, including equality evidence and product payloads indexed by an earlier retained field or an earlier `forall`. An erased binder or equality can follow an unpacked payload. Compiler strict-field flags can unpack an independent retained witness in a positional constructor without result equalities or a post-field telescope; retained witnesses that scope other types, belong to records, or precede a post-field telescope or result equality stay boxed. TH `ForEachT` carries multiplicity and specificity for named, annotated function binders. | `NativeAbsurdForEachCoverage`, `NativeLinearForEachAndExtendedLet`, `NativeTHForEach`, `NativeIndexedFin`, `UnpackRetainedCon`, `UnpackRetainedRecord`, `UnpackEqRetained`, `UnpackRetainedTelescope`, `UnpackRetainedWitness`, `RoadmapDependentProductsUncertifiedCall`; L3, C1, C4 |
| [Dependent sums](https://ghc.serokell.io/dh#dependent-sums) | Pending | Implemented | `some` types, `Pair`, refinement on a match, dependent records, `let`-bound dot receivers, nested dot projections (`b.inner.letters`), multi-constructor dependent records, and `UNPACK` on ordinary fields of positional retained constructors and dependent records, including equality evidence, work. `let` receivers must be non-cyclic, custom `HasField` instances take precedence, and retained `foreach` fields that scope other types, belong to records, or precede a post-field telescope or result equality stay boxed (C4). A case on a checked call that returns a single-constructor existential can refine a boxed result when the branch has no dependent captures or incoming dependent Givens. An unsigned retained record can infer a higher-order parameter kind from its fields and quantify over arrow matchability. | `NativeScopedSumMatch`, `NativeGadtRetainedSum`, `NativeParamDependentRecordUpdate`, `UnpackRetainedCon`, `UnpackRetainedRecord`, `UnpackEqRetained`, `RoadmapDependentSums`, `RoadmapDependentSumsLetDot`, `RoadmapDependentSumsNestedDot`, `RoadmapDependentSumsMultiCon`, `NativeExistentialCallCase`, `RetainedConMatchabilityKind`; C4, L16, L23 |
| [Dependent Core language](https://ghc.serokell.io/dh#dependent-core-language) | Pending | Partial | Native dependent Core passes Core Lint, STG Lint and Cmm Lint at `-O2`, with homogeneous Core equality (`~#`, `~R#`, `~P#`). [CORE.md](CORE.md) writes out the typing rules, and the core fragment is mechanized in `dependent-haskell-core`; extensions beyond the mechanized kernel are checked by Core Lint. In a programmatic module with `LogicalTypes`, a saturated call of a named monomorphic unary function with a boxed result can evaluate an ordinary `Bool` argument at a `%L` parameter, as in `report (Map.null m)` in the [Showcase](Showcase.hs). Partial calls still require static evidence. A programmatic traversal can validate the list view of a sequence and use a certified builder to pass the rebuilt sequence in a data wrapper to a `%L` callback. An exhaustive ordinary function can retain its legacy certificate when its module also contains a retained proof. A caller that uses the certificate must supply finite arguments. | `NativeDepFunUnfolding`, `NativeSimplifier`, `NativeHomogeneousGadtBinders`, `RoadmapDependentCoreLanguage`, `LogicalBoolObservation`, `LogicalNewtypeField`, `LogicalDynamicSequence`, `SystemDELogicalReturnIface`; L9 |
| [Universal promotion](https://ghc.serokell.io/dh#universal-promotion) | Pending | Implemented | Aggregate of function promotion, syntactic sugar, data family promotion, literals, unboxed types, and classes. | See the subtasks |
| [Promote literals](https://ghc.serokell.io/dh#promote-literals) | Pending | Implemented | `Natural`, `Char`, `Symbol`, `Int`, `Word`, `Integer` (small `'IS` and large `'IP`/`'IN`), `Double`, and `Float` literals promote in types and retained arguments, as do string literals at kind `String`, polymorphic numerals under `Num a`, and numerals at a user type through certified guard or `if` `Num` instances. Open evaluation reads back a `Char` literal at kind `Char`. Checked equations also support a boxed pair of a copied argument and a `Char` literal in either order. A closed call can use an overloaded string at a known argument kind, for example `unpack "λ"` through `IsString Text`. Integer literals at a known user kind can use the selected ground `Num.fromInteger` through closed evaluation when no registered conversion applies. Standalone ground `IsString` literals use closed readback or an opaque application of the selected worker, such as `pack` for `Text`. Negative literals under an abstract `Num` constraint reduce at `Int`, `Word`, `Integer`, `Float`, and `Double`. Specialization at `Natural` or a user `Num` instance stays unreduced. | `NativeNegativeNumeral`, `NativeNegativeNumeralWrong`, `NativePolymorphicNegativeNumeral`, `NativePolymorphicNegativeNumeralWrong`, `NativeIntLiterals`, `NativeAutoNumLiterals`, `NativeNumeralGhci`, `NativeStringLiteralKind`, `RoadmapPromoteLiteralsInteger`, `RoadmapPromoteLiteralsFractional`, `RoadmapPromoteLiteralsPoly`, `RoadmapPromoteLiteralsUserNumIf`, `DependentPromotedLiterals`, `DependentPromotedLiteralsRun`, `NativeOpenCharReadback`, `NativeClosedOverloadedString`; L6 |
| [Promote Char](https://ghc.serokell.io/dh#promote-char) | Completed | Upstream completed |  | `T11342a` |
| [Promote Natural](https://ghc.serokell.io/dh#promote-natural) | Completed | Upstream completed |  | `T10776` |
| [Promote unboxed types](https://ghc.serokell.io/dh#promote-unboxed-types) | Pending | Implemented | Constructors with `Int` or `Integer` fields promote, including large `'IP` and `'IN` values. With `DependentTypes`, closed families can infer unlifted parameter and result kinds from equations over unboxed tuple and sum types and promoted constructors of unlifted datatypes and newtypes. Open calls can return literals at `Int#`, `Word#`, `Char#`, `Double#`, and `Float#`, and boxed literals at `Float` and `Double`. With `DependentTypes` and `ExtendedLiterals`, fixed-width sized primitive type literals (`Int8#` through `Word64#`) promote with wrapping overflow semantics and read back across interfaces. With `DependentTypes` and `UnboxedSums`, source syntax (`(# x \| #)`, `(# \| y #)`) and Template Haskell can name promoted unboxed sum alternatives in interfaces. Runtime value binders require fixed representations. | `NativeUnboxedTupleAndCharPrim`, `RoadmapPromoteUnboxedTypesIntegerField`, `RoadmapPromoteUnboxedTypesUnliftedKind`, `DependentUnliftedKinds`, `NativeOpenPrimitiveReadback`, `RoadmapInferPromotedUnboxedKinds`, `NativePromotedUnboxedSumIface`, `TypePromotedUnboxedSumPrint`, `SizedPrimTyLit`, `SizedPrimTyLitO2`; E4, L8 |
| [Homogeneous equality](https://ghc.serokell.io/dh#homogeneous-equality) | Pending | Implemented | Core primitive equalities `~#`, `~R#`, and `~P#` each bind one shared kind (`forall k. k -> k -> CONSTRAINT ZeroBitRep`). Heterogeneous intermediate solver equalities retain both endpoints during typechecking. | `RoadmapHomogeneousEquality`, `HomEqUnliftedKindDeferred` |
| [Promote classes](https://ghc.serokell.io/dh#promote-classes) | Pending | Implemented | Certified ground, polymorphic, constrained, and multi-parameter instances reduce in types. Checked unary methods can return boxed machine integer literals through a direct or superclass dictionary. Unary ground calls and scoped calls can mix required and reordered specified class parameters, and GADT equalities can refine scoped arguments before dictionary selection. A checked unary call reduces with exact known instance evidence, whereas a caller-supplied rigid dictionary, curried calls, and method-polymorphic indices stay abstract. | `NativeMultiParamMethodOpenEq`, `NativeTableLocalInstance`, `NativePromotedClassHeader`, `NativeScopedRequiredHeader`, `NativeScopedRigidHeader`, `ScopedGadtWrongEvidence`, `NativeScopedBinary`, `NativeScopedHigher`, `RoadmapPromoteClasses`, `RoadmapPromoteClassesDictionary`, `RoadmapPromoteClassesFoldrNil`; L5 |
| [Function promotion](https://ghc.serokell.io/dh#function-promotion) | Pending | Implemented | Structural functions (including mutual indexed SCCs and sub-pattern recursion), Prelude list functions, lambdas, imported instance methods, bare and imported 0-ary top-level constants (published at `-O0` via `ghc.type-eval-bodies.v1` when `-fwrite-source-equations` is active), functions returning dependent pairs, and closed calls over `Int`, `Word`, and `Integer` reduce in types. Boundary: withheld bodies stay opaque `TermVarTy`, uncertified helpers (`U:f`, L2) and unverified user rewrite rules (L4) stay opaque. | `NativeSourceTable`, `NativeStructuralCountdown`, `NativeMutualLargeElimData`, `DepPairInType`, `BareTopLevelConstant`, `BareTopLevelConstantImported`, `OpenTypeEvalO0`, `RoadmapFunctionPromotionConstant`, `RoadmapFunctionPromotionImportedConstant`, `TopLevelConstantTypeMismatch`; L2, L4, L6 |
| [Promote syntactic sugar](https://ghc.serokell.io/dh#promote-syntactic-sugar) | Pending | Implemented | Direct type-level `if`, left and right sections, `\case` and `\cases`, ranges with an end expression, and list comprehensions with generators and Boolean guards. | `RoadmapPromoteSyntacticSugar`, `NativePromotedSugar`, `NativePromotedSugarOpen`, `NativePromotedSugarQuote`, `NativePromotedRanges`, `NativePromotedComprehensions` |
| [Data family promotion](https://ghc.serokell.io/dh#data-family-promotion) | Pending | Implemented | Constructors of checked instances promote, including poly-kinded instances, unlifted instances, and representation-polymorphic newtypes. Retained constructors in lifted instances support existential and late binders, post-field nominal equalities, and refined results. Promotion of a positional retained telescope requires lazy fields. Promotion rejects written class contexts and prefix contexts. | `NativeDataFamilyPromotion`, `NativeDataFamilyPrimitiveFields`, `NativeRetainedFamilyField`, `NativeRetainedFamilyResult`, `NativeRetainedFamilyBadEquality`, `NativeRetainedFamilyClassPromotion`, `NativeDataFamilyNewtypeExistential`, `NativeDataFamilyTuplePromotion`, `DataFamilyDepMatch`, `RoadmapDataFamilyPromotion`, `RoadmapDataFamilyPromotionDependentMatch`; C5 |
| [Closed term evaluator](https://ghc.serokell.io/dh#closed-term-evaluator) | Pending | Implemented | The card example works. Closed calls over `Natural`, `Char`, `Bool`, `Int`, `Word`, `Integer` (`'IS`, `'IP`, `'IN`), `Double`, `Float`, `fromIntegral`, numeral-first `List Int` equalities, lists, boxed data, and certified guard or `if` `Num` instances evaluate. Boundary: a ground numeral can use its selected context-free `Num.fromInteger` when closed evaluation can represent the result; unavailable or non-total conversions remain unsupported (L6). | `NativeClosedLength`, `NativeSameModuleClosedEvalRun`, `NativeClosedLists`, `RoadmapClosedTermEvaluator`, `RoadmapClosedTermEvaluatorWord`, `RoadmapClosedTermEvaluatorInteger`, `RoadmapClosedTermEvaluatorNumeralFirst`, `RoadmapClosedTermEvaluatorFromIntegral`, `DependentPromotedLiterals`; L6 |
| [Open term evaluator](https://ghc.serokell.io/dh#open-term-evaluator) | Pending | Implemented | The card example `id a`, open list equations, mutual indexed SCCs, term-only imported callees, imported instance methods (`bimap`/`fmap`/`foldr`), bare and imported 0-ary constants (at `-O0` via `ghc.type-eval-bodies.v1` when `-fwrite-source-equations` is active), and sub-pattern recursion reduce. A signed monomorphic nonrecursive local function can use checked equations when it captures unrestricted logical indices of closed types. A pattern must bind each index, and each index must be in scope at the call. With rewrite rules on (`-O1`, `-O2`), GHC trusts boot-library rules and equationally verified user rules, and refuses an unverified user rule that can change a call (L4). Boundary: withheld bodies stay opaque `TermVarTy` indices (L6), and non-total or uncertified bindings stay opaque (T1). | `NativeOpenIdentity`, `NativeOpenMap`, `RoadmapOpenTermEvaluator`, `BareTopLevelConstant`, `BareTopLevelConstantImported`, `OpenTypeEvalO0`, `VerifiedUserRulesLocal`, `VerifiedUserRulesImported`, `LargeElimLocalsTerm`; L4, T1, L14 |
| [Type-level lambdas](https://ghc.serokell.io/dh#type-level-lambdas) | Pending | Implemented | The card example needs `Map :: (a %U -> b) -> ...` or no kind signature. Proposal #242 makes an unannotated higher-order arrow matchable. | `NativeTypeLambda`, `NativeTypeLambdaEta`, `NativeTypeLambdaCaptureU` |
| [Type-level let-bindings](https://ghc.serokell.io/dh#type-level-let-bindings) | Pending | Implemented |  | `NativeTypeLet`, `NativeTypeLetParamSynonym` |
| [Type-level case-expressions](https://ghc.serokell.io/dh#type-level-case-expressions) | Pending | Implemented | A case on a rigid variable stays stuck. A case inside a `%L` type lambda can reduce on a finite constructor argument, including a case that projects a product field. | `NativeTypeCase`, `NativeTypeCaseScopedResult`, `LogicalTypeLambdaCase` |
| [Clean up the language](https://ghc.serokell.io/dh#clean-up-the-language) | Pending | Partial | Aggregate. Syntactic unification and visible forall are partial. | See the subtasks |
| [Dependency analysis](https://ghc.serokell.io/dh#dependency-analysis) | Accepted | Implemented | A type declaration can use a term function that the module defines later. Boundary: full joint term/type dependency groups and declaration-splice boundaries remain limited. | `NativeSourceTable`, `NativeStagedCalleeTable`, `RoadmapDependencyAnalysis`, `T12088a` |
| [Existential quantification](https://ghc.serokell.io/dh#existential-quantification) | Pending | Implemented | `exists` types (including multi-binder and interleaved `exists`/`/\`) with implicit packing, `Pack`, `withEvidence`, lazy implicit opening of qualified pairs `C /\ t` across applications, tuples, lists, `if` conditions, `case` scrutinees/patterns (constructors and literals), singleton non-recursive `let` RHSs, function equations, lambdas, and `foreach`+`exists` ambiguity checking work. Unused parameters are not opened eagerly. A singleton nonrecursive `let` can open a package through a vanilla lifted newtype constructor. The pattern determines demand, and the witness remains scoped to the `let`. | `NativeExistsQualifiedPack`, `NativeExistsQualifiedOpen`, `NativeExistsQualifiedOpenFail`, `NativeExistsTierB`, `NativeExistsTierBFail`, `NativeExistsInferredResult`, `NativeExistentialSource`, `RoadmapExistentialQuantification`, `RoadmapExistentialQuantificationQualifiedOpen`, `NativeExistsLazyProductLet`; L19 |
| [Unsaturated type families](https://ghc.serokell.io/dh#unsaturated-type-families) | Accepted | Implemented | Matchability uses modifier syntax (`%M`, `%U`, `%m`). An unannotated higher-order arrow in a kind signature is matchable, as Proposal #242 requires. | `NativeUnsaturatedFamily`, `NativeLaterMatchability`, `NativeMatchabilityPolyFamily` |
| [Constrained type families](https://ghc.serokell.io/dh#constrained-type-families) | Pending | Implemented | An associated family at a type without a class instance is rejected. | `NativeConstrainedFamily`, `NativeStandaloneConstrainedFamily`, `NativeConstrainedFamOmitPremise` |
| [Modifiers syntax](https://ghc.serokell.io/dh#modifiers-syntax) | Completed | Upstream completed |  | `Modifiers` |
| [Standalone kind signatures](https://ghc.serokell.io/dh#standalone-kind-signatures) | Completed | Upstream completed |  | `saks001` |
| [Deprecate CUSKs](https://ghc.serokell.io/dh#deprecate-cusks) | Accepted | Implemented | `-XCUSKs` emits a deprecation warning that suggests `-XStandaloneKindSignatures`, `-XNoCUSKs` stays silent, and `-Wcusks` is part of `-Wcompat`. Boundary: deprecation warns without removing CUSKs; `Haskell98` and `Haskell2010` keep CUSKs on for compatibility, while `GHC2021`, `GHC2024` and `DependentTypes` keep them off (E2). | `CuskWarning`, `CuskWarningDefault`, `CuskWarningCompat`, `RoadmapDeprecateCusksCompat`, `RoadmapDeprecateCusksFlag`, `RoadmapDeprecateNoCusksFlag`; E2 |
| [Invisible type arguments](https://ghc.serokell.io/dh#invisible-type-arguments) | Completed | Upstream completed |  | `Vta1`, `T17594a` |
| [Invisible binders in types](https://ghc.serokell.io/dh#invisible-binders-in-types) | Completed | Upstream completed |  | `T22560a` |
| [Invisible binders in functions](https://ghc.serokell.io/dh#invisible-binders-in-functions) | Completed | Upstream completed |  | `T17594a` |
| [Invisible binders in constructors](https://ghc.serokell.io/dh#invisible-binders-in-constructors) | Completed | Upstream completed | `@a` binders in pattern synonyms (GHC #27642) are not implemented here either. | `TyAppPat_Existential` |
| [Visible type applications](https://ghc.serokell.io/dh#visible-type-applications) | Completed | Upstream completed |  | `Vta1` |
| [Visible kind applications](https://ghc.serokell.io/dh#visible-kind-applications) | Completed | Upstream completed |  | `T12045a` |
| [Syntactic unification](https://ghc.serokell.io/dh#syntactic-unification) | Accepted | Partial | `Int -> Bool`, `foreach`, and `∏` work as term-syntax arguments. Structural index unification covers retained indices, promoted constructors, and opaque `TermVarTy` constants. The equality solver infers unmatchable result functions from Miller-pattern arguments (E3). The grammar and internal `HsExpr` and `HsType` ASTs remain distinct (#25121). `exists` and `some` need the `type` herald in term syntax. Types outside argument positions stay parse errors (#24159). | `NativeProposal378PatternsAndT2T`, `NativeTermSomeExists`, `NativeForallTypeArgument`, `RoadmapSyntacticUnification`, `NativeDependentCompose`, `NativeMillerCapturedEta`, `NativeMillerInvalidPatterns`; E3, L9 |
| [Namespace management](https://ghc.serokell.io/dh#namespace-management) | Accepted | Implemented | Namespaced fixity declarations, namespaced `WARNING` pragmas and the `data` herald in types work. | `T14032a`, `T24396`, `NativeDataHeraldInTypes` |
| [Pun warnings](https://ghc.serokell.io/dh#pun-warnings) | Accepted | Implemented | `-Wpun-bindings` and `-Wpun-uses` (Proposal #765). | `ToplevelPunBindings`, `PunUses` |
| [Namespace-specified imports](https://ghc.serokell.io/dh#namespace-specified-imports) | Completed | Upstream completed |  | `T25899b` |
| [No list or tuple puns](https://ghc.serokell.io/dh#no-list-or-tuple-puns) | Completed | Upstream completed | `DependentTypes` does not imply `NoListTuplePuns` (E1). | `ListTuplePunsSuccess1` |
| [Visible forall](https://ghc.serokell.io/dh#visible-forall) | Pending | Partial | Aggregate. Kinds, functions, GADTs, class method headers, and prefix pattern synonyms work; syntactic unification remains partial and interleaved pattern-synonym binders remain limited. | See the subtasks |
| [Visible forall in kinds](https://ghc.serokell.io/dh#visible-forall-in-kinds) | Completed | Upstream completed |  | `T16326_Compile1` |
| [Required type arguments](https://ghc.serokell.io/dh#required-type-arguments) | Completed | Upstream completed |  | `T22326_idv`, `T23738_basic` |
| [Visible class variables](https://ghc.serokell.io/dh#visible-class-variables) | Pending | Implemented | `-XClassMethodHeaders` (provisional Proposal #267; implies `-XRequiredTypeArguments`) supports visible method headers such as `bitSize b :: Int`, polymorphic and wildcard type patterns, `DeriveAnyClass`, `GeneralizedNewtypeDeriving`, and `hs-boot` interfaces. | `VisibleClassVariables`, `VisibleClassVarsWildcards`, `VisibleClassVarsGndClient`, `VisibleClassVarsBootOk`, `RoadmapVisibleClassVariables`; provisional spec: [specs/visible-class-variables.md](specs/visible-class-variables.md) |
| [Visible forall in GADTs](https://ghc.serokell.io/dh#visible-forall-in-gadts) | Completed | Upstream completed |  | `T25127_data` |
| [Visible forall in pattern synonyms](https://ghc.serokell.io/dh#visible-forall-in-pattern-synonyms) | Pending | Implemented | Visible `forall` binders in pattern synonyms work across declarations, matching, Template Haskell, and interfaces, including interleaved value arguments, late universals, late existentials, and late provided contexts (`L20`). | `PatSynVisForAll`, `PatSynInterleaved`, `PatSynVisForAllTh`, `PatSynLateSteps`, `PatSynLateStepsO2`; L20; provisional spec: [specs/vdq-pattern-synonyms.md](specs/vdq-pattern-synonyms.md) |
| [Visibility coercions](https://ghc.serokell.io/dh#visibility-coercions) | Completed | Upstream completed | Coercing between matchable (`@M`) and unmatchable (`@U`) function types fails because matchability equality is nominal (`CoerceToVDQ` is marked `expect_fail`; M1). Coercion works when both sides share `@U`. | `RoadmapVisibilityCoercions`, `CoerceToVDQUnmatchable`; M1 |
| [Nested quantification in GADTs](https://ghc.serokell.io/dh#nested-quantification-in-gadts) | Accepted | Implemented | `forall`, `forall ->` and contexts can follow fields in a prefix constructor. Prefix contexts and existentials, and post-field existential/required `forall` binders, equality contexts, and class constraints also work in eligible retained telescopes. A late type variable can index the result when the resulting equality preserves its kind. Promotion accepts the nominal equality subset and excludes class constraints (C1, C3). | `NativeAlternatingBinders`, `NativeInterleavedForEachForall`, `GadtNestedContextStockOk`, `RetainedFieldExistential`, `LateConstructorResult`, `HasochismOrderedMerge`; C1, C3 |
| [Embed types](https://ghc.serokell.io/dh#embed-types) | Completed | Upstream completed |  | `T22326_idv` |
| [Term variable capture](https://ghc.serokell.io/dh#term-variable-capture) | Completed | Upstream completed | Under `DependentTypes`, a name that is a term variable refers to the term in a type, as Proposal #378 specifies. | `T22513a` |
| [No star kind syntax](https://ghc.serokell.io/dh#no-star-kind-syntax) | Completed | Upstream completed |  | `RoadmapNoStarKindSyntax` |
| [The forall keyword](https://ghc.serokell.io/dh#the-forall-keyword) | Completed | Upstream completed |  | `T20609` |
| [The tilde operator](https://ghc.serokell.io/dh#the-tilde-operator) | Completed | Upstream completed |  | `RoadmapTheTildeOperator` |
| [The dot type operator](https://ghc.serokell.io/dh#the-dot-type-operator) | Completed | Upstream completed |  | `RoadmapTheDotTypeOperator` |
| [Whitespace-sensitive operators](https://ghc.serokell.io/dh#whitespace-sensitive-operators) | Completed | Upstream completed |  | `RoadmapWhitespaceSensitiveOperators` |
| [Unify type and kind variables](https://ghc.serokell.io/dh#unify-type-and-kind-variables) | Completed | Upstream completed |  | `InferDependency`, `KindLevels` |
| [Unify types and kinds](https://ghc.serokell.io/dh#unify-types-and-kinds) | Completed | Upstream completed |  | `Dep1`, `KindEqualities` |

### Promoted syntax example

```haskell
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module RoadmapPromoteSyntacticSugar where

import Data.Type.Equality ((:~:)(Refl))

type Selected = [b | b <- [False .. True], b]

onlyTrue :: Selected :~: [True]
onlyTrue = Refl
```

Sections follow the existing restrictions on type lambdas and calls in
types. Enable `LambdaCase` for `\case` and `\cases`. Each `\cases`
alternative has the same positive number of patterns. Ranges use the
available `Enum` operations. A comprehension guard can leave the result
stuck, and nested generators can require `UndecidableInstances`.
Release qualification also checks ordinary term syntax, Template Haskell,
and exact printing.

## Open work

[LIMITATIONS.md](LIMITATIONS.md) lists the known limitations. Its table
gives the status of each entry. By roadmap card:

- **L1**: implemented; GHC promotes a retained constructor with an equality
  context after a retained field, with a computed result index, or with
  several retained fields. Prefix contexts, class contexts and strict
  positional fields stay unpromotable; see L10 (universal promotion).
- **L2**: implemented; checked equations for a function that calls an
  uncertified helper are published on its opaque head `U:f` while closed
  calls still run `ClosedEval` first (function promotion).
- **L3**: implemented; a saturated call of a top-level function without
  checked equations is accepted as a retained argument via `U:f`
  (dependent products).
- **L4**: implemented for the rules of the boot libraries; a user rule that
  can change a call is still refused (open term evaluator, function
  promotion).
- **L5**: certified ground, polymorphic, constrained, and multi-parameter class
  instances reduce in types; a checked unary call reduces with exact known
  instance evidence, whereas a caller-supplied rigid dictionary, curried calls,
  and method-polymorphic indices stay abstract (promote classes).
- **L6**: closed calls over `Int`, `Word`, `Integer` (`'IS`, `'IP`, `'IN`),
  `Double`, `Float`, `fromIntegral`, numeral-first `List Int` equalities,
  certified `if` `Num` instances, bare and imported 0-ary top-level constant
  unfolding (published at `-O0` via `ghc.type-eval-bodies.v1` when
  `-fwrite-source-equations` is active), and calls returning dependent pairs
  compute in types; withheld bodies stay opaque `TermVarTy`, a ground numeral
  can use its selected context-free `Num.fromInteger` when closed evaluation
  can represent the result, and unavailable or non-total conversions remain
  unsupported (function promotion, promote literals, closed term evaluator).
- **L7**: implemented; `~#`, `~R#`, and `~P#` are homogeneous (homogeneous
  equality, dependent Core language).
- **L8**: implemented; unlifted kinds, open primitive literal readback, and
  fixed-width sized primitive type literals (`Int8#` through `Word64#`) under
  `DependentTypes` and `ExtendedLiterals` work (promote unboxed types).
- **L9**: items deferred to upstream GHC or separate work, covering `#25121`
  (`HsExpr`/`HsType` AST unification), `#24159` (non-argument type syntax),
  `#27642` (pattern-synonym `@a` binders), and `Dependent Core language`
  formalization and termination-modality work.

- **L10 to L22**: open limits in the promotion of retained constructors
  (L10), the domains of retained binders (L11), the positions of `foreach`
  (L12), pattern matching on retained values (L13), calls in types that do
  not reduce (L14), closed evaluation (L15), retained arguments (L16),
  compiler options and backends (L17), Template Haskell (L18), existential
  types (L19), visible `forall` in pattern synonyms (L20), and boot files
  (L21), and the totality and positivity checks (L22).

Other open items:

- Provisional specs [visible forall in pattern synonyms](specs/vdq-pattern-synonyms.md)
  and [visible class variables](specs/visible-class-variables.md) still require
  accepted GHC proposals before entering upstream GHC.

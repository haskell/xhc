# Known limitations

This document lists the known limitations of Dependent Haskell in GHC:
programs that the sources allow, but that GHC rejects or accepts only in
part. Each entry gives the limit, the reason or the code that imposes it,
the workaround, and the status.

Each entry has a stable name, such as L1, so that other documents can refer
to it. An entry stays when GHC removes its limit. Its status then says
Implemented, and the entry records the resolution. An entry with the status
Partial or Open is a work item.

[IMPLEMENTATION-NOTES.md](IMPLEMENTATION-NOTES.md) records the design
decisions. Entry E3 there (syntactic unification) also has status Partial.

| Entry | Limit | Status |
|---|---|---|
| L1 | Promotion of a constructor with a post-field telescope | Implemented |
| L2 | A function that calls a function without a table | Implemented |
| L3 | A call without checked equations as a retained argument | Implemented |
| L4 | Prelude functions with rewrite rules | Implemented |
| L5 | A class method with a dictionary from a constraint | Implemented |
| L6 | Computation over numeric types and constants in types | Partial |
| L7 | Homogeneous equality | Implemented |
| L8 | Unlifted kinds and primitive results | Implemented |
| L9 | Items deferred to upstream GHC or separate work | Deferred |
| L10 | Promotion of a retained constructor: remaining shapes | Open |
| L11 | Domains of retained binders | Partial |
| L12 | Positions that do not accept `foreach` | Open |
| L13 | Pattern matching on retained values | Open |
| L14 | Calls in types that do not reduce | Open |
| L15 | Closed evaluation and imported tables | Open |
| L16 | Retained arguments | Open |
| L17 | Compiler options and backends | Partial |
| L18 | Template Haskell | Implemented |
| L19 | Existential types | Open |
| L20 | Visible `forall` in pattern synonyms | Implemented |
| L21 | Boot and signature files | Implemented |
| L22 | The totality and positivity checks | Open |
| L23 | Interactions with other GHC extensions | Open |

## L1. Promotion of a constructor with a post-field telescope

- **Former limit:** a constructor whose context after a retained field
  contains an equality, such as
  `LTNat :: foreach (z :: Nat) -> (n ~ plus m (S z)) => Cmp m n`, or a
  retained constructor with a computed result index, such as
  `LTNatA :: foreach (z :: Nat) -> CmpA m (plus m (S z))`, could not be
  used as a promoted constructor in a type.
- **Resolution:** GHC promotes retained constructors with post-field type
  or nominal equality binders (`dcTeleBndrs`) and retained constructors with
  a result equality (`dcEqSpec`). Each retained field becomes a dependent
  `TyConBinder` whose variable replaces the runtime `Id` in later binder
  kinds, field types, and the result kind. Each post-field nominal equality
  becomes an inferred `CoVar` binder (`Phantom` role). Type-level
  applications emit a Wanted nominal equality via `unifyType` (so ill-typed
  promotions fail to type-check), and type-family LHS patterns allocate a
  fresh pattern `CoVar` quantified in `CoAxBranch.cab_cvs` (matching via
  `GHC.Core.Unify`). No interface format change is required.
- **Remaining boundary:** promotion rejects constructors with prefix contexts
  (`dcOtherTheta`) or post-field class constraints (`Show a =>`). See IMPLEMENTATION-NOTES C3
  for the exception to Proposal #547 for post-field nominal equalities.
- **Status:** Implemented (tests `DependentPromoteRetainedTele`,
  `DependentPromoteRetainedTeleFail`, and `RetainedFieldEqPromoteFail`).
  See `Note [Promoting constructor telescopes with equalities]` in
  `GHC.Core.DataCon`.

## L2. A function that calls a function without a table

- **Sources:** the thesis (section 3.3.3): "Idris embraces partiality, but then
  refuses to evaluate partial functions during type-checking. Dependent Haskell,
  on the other hand, does not care about totality." GHC Proposal #378 makes a
  call that GHC cannot reduce equal only to itself.
- **Former limit:** a function whose equation calls a function without
  checked equations got no table. A data declaration then saw only the
  opaque head `U:f`, and no equation of `f` reduced, also the equations
  that did not make the call.
- **Intended rule:** `f` gets its table, and the call becomes the opaque head
  `U:g`. The closed evaluator still runs first, and the table is only the
  fallback, so a call that reduces today still reduces.
- **Former workaround:** give the helper checked equations, or move the
  uncovered case into a separate function. GHC no longer needs this.
- **Status:** Implemented. `GHC.Tc.Gen.SourceTable.uninterpEquationTables`
  publishes checked structural equations directly on the opaque head `U:f`
  (referencing uncertified callees via their opaque `U:g` families) without
  installing a `T:f` table. Closed calls still run `ClosedEval` first, and
  body withholding (`withholdSourceBodies`) strips equations from `U:f` when
  the export list hides the body of `f`.

## L3. A call without checked equations as a retained argument

- **Sources:** GHC Proposal #378 (section "Dependent application and the
  Static Subset") allows `f (reverse xs)` as an argument: "reverse equals only
  itself and xs equals only itself".
- **Resolution:** Under `-XDependentTypes` (or with an active type-checker
  plugin), a saturated call of a top-level function `g` without checked
  equations is accepted as a retained `foreach` argument. Its index is the
  opaque closed family application `U:g args`, recorded via `UninterpTableId`
  so Desugar, Simplifier, CorePrep, Core Lint, and interface unfoldings keep
  the same index across passes and modules. Two distinct uncertified calls
  never unify, and body withholding (`WithheldBodyId`) stays preserved.
- **Status:** Implemented (tests `RoadmapDependentProductsUncertifiedCall`,
  `NativeRetainedScrutineeUncertified`, `DependentUninterpEquations`, and
  `DependentUninterpMismatchFail`).

## L4. Prelude functions with rewrite rules

- **Former limit:** when rewrite rules were on (`-O1` and `-O2`),
  GHC refused a proof that used the equations of `map` or `(++)` from
  `Prelude` (GHC-83605). For example, this proof compiled at `-O0` and failed
  at `-O1`:

  ```haskell
  l :: forall (f :: Bool -> Bool) (x :: Bool) (xs :: List Bool).
       map f (x : xs) :~: (f x : map f xs)
  l = Refl
  ```

- **Resolution:** GHC trusts the rewrite rules of the GHC boot libraries,
  for example base, as it does for closed calls. So `l` compiles at `-O0`,
  `-O1` and `-O2`. A trusted rule can make a call diverge or raise an
  exception where its equations give a value, but it never makes the call
  return a different value. So the guarantees hold up to divergence, as the
  guarantees of Haskell do. See `Note [Rewrite rules and final-Core tables]`
  in `GHC.Tc.Gen.SourceTable`.
- **Still refused:** an unverified user rule, that is a rule outside the boot
  libraries whose left-hand and right-hand sides do not normalize to
  equivalent open Core expressions under the checked source definitions (or
  whose right-hand side reaches a function with an unverified rule). User
  rules that verify equationally under `GHC.Core.OpenWhnf.openExprEqM` (with
  exhaustive splitting on small finite nullary-constructor datatypes such as
  `Bool`) and across their transitive RHS closure are accepted at `-O1`/`-O2`,
  together with the checked mapper shapes (identity, cons, and composition
  traversals). Unsound rules such as `map f xs = []`, `build g = []`, or
  `double n = S (double n)` remain refused (GHC-83605). See
  `Note [Equational verification of user rewrite rules]` in
  `GHC.Tc.Gen.SourceTable`.
- **Status:** Implemented for boot-library rules and equationally verified
  user rules (tests `NativePreludeRulesProof`, `VerifiedUserRulesLocal`,
  `VerifiedUserRulesImported`, `UnverifiedUserRuleLocalFail`,
  `UnverifiedUserRuleTransitiveFail`, `NativePreludeUserRule`,
  `NativePreludeBuildRule`, `NativePreludeLocalBuildRule`,
  `NativeClosedCallBuildRule`, and `NativeClosedCallBuildRuleImported`).

## L5. A class method with a dictionary from a constraint

- **Former limit:** GHC did not reduce a class method in a type when the
  method got its dictionary from a constraint. For example:

  ```haskell
  class Size a where
    size :: a -> Nat

  g :: Size a => foreach (x :: a) -> Vec (size x) Char -> Int
  ```

  With an instance `Size Bool`, GHC rejected the call `g True v` with
  GHC-83605, and `let t = True in g t v` failed with GHC-83865 because
  `size @Bool $dSize t` did not reduce.
- **Resolution:** `ClassAppTy` and `IfaceClassAppTy` support ground,
  polymorphic, constrained, and multi-parameter class instances,
  reducing class methods in types through certified instances and
  verified superclass dictionary projections. A checked method equation can
  return the boxed machine integer from an `I#` literal. Its interface
  preserves the integer and the selected instance method. A checked unary
  call reduces when exact known instance evidence is available. Visible
  type application on a nullary constructor can fix the receiver type,
  as in `result (Empty @Bool)`. A caller-supplied rigid dictionary stays
  abstract. Curried and method-polymorphic indices remain abstract.
- **Same-module instances:** A closed call can inspect a checked class
  dictionary with superclass fields. `LocalOrdDefaults` checks stock
  `compare`, inherited `min`, and an overridden `max`.
  `LocalOrdDefaultRule` checks the rewrite rule restriction.
- **GADT branches:** An equality-only branch can fix a rigid type argument
  before dictionary selection. Written and inferred arguments use the same
  equality solver. A lexical class dictionary keeps its identity.
  `NativeScopedRigidHeader` exercises both paths.
- **Method headers:** A unary method can use reordered specified and
  required class arguments in a type. Source equations use the checked
  selector telescope to recover the class predicate and its instance. An
  eligible rigid dictionary stays in the index as an opaque method
  application. The `NativePromotedClassHeader` and
  `NativeScopedRequiredHeader` tests check both ground and scoped calls.
- **Curried scoped calls:** `ClassAppTy` holds the selected dictionary and
  the first operand. Ordinary applications check each following operand
  against the next unrestricted argument type. The result remains abstract.
  `NativeScopedBinary` checks `(==)`, `max`, and `(<>)` across interfaces.
- **Polymorphic scoped methods:** The selector telescope identifies the
  arguments for the class and the method. Core passes the dictionary between
  these arguments. The interface stores both groups in the existing argument
  list. `NativeScopedHigher` checks `fmap` and a method with a polymorphic
  kind across interfaces.
- **Status:** Implemented.

## L6. Computation over numeric types and constants in types

- **Former limit:** a function over `Int`, `Word`, or `Integer` did not
  compute in a type. With `addOne :: Int -> Int` and `addOne x = x + 1`, the
  type `addOne 2` stayed stuck, a closed call with an `Int` argument stayed
  stuck, and GHC refused a closed call with an `Int` result, such as
  `length [True, False, True]` (GHC-70565).
- **Resolution:** the closed evaluator supports `Int`, `Word`, and small
  `Integer` values (`'IS n#`) as arguments and results, also in lists,
  together with `fromIntegral`, numeral-first `List Int` equalities (such as
  `[2, 4, 6] :~: doubleAll [1, 2, 3]`), and user `Num` instances whose
  `fromInteger` uses guards or `if` expressions. An `Int` value in a type is
  `'I# n#`, as for an `Int` numeral. So `addOne 2` reduces to `3`,
  `fromInt 2` to `S (S Z)`, and `length [True, False, True]` to `3`. A
  numeral operand takes the kind that the function expects. An operand with
  a kind signature, such as `compare (2 :: Natural) (3 :: Natural)`, is
  accepted. See `Note [Int values in closed calls]` in `GHC.Tc.Gen.ClosedEval`.
  A promoted list of numerals at kind `List Int`, such as `[1, 2, 3]`, is a
  list of `Int` values, so `doubleAll [1, 2, 3]` reduces to `[2, 4, 6]`.
  See `Note [Kind-checking explicit lists]` in `GHC.Tc.Gen.HsType`. A
  nullary `Int` constant works both bare and as an argument to a closed call
  over `Int` (for example `two :~: 2` and `addOne two :~: 3`), 0-ary
  algebraic top-level constants unfold bare and under functions in types (both
  same-module and imported with `(..)` at `-O1`/`-O2`, keeping withheld and
  missing-body imported constants opaque as `TermVarTy` with matching retained
  arguments), and calls of total functions returning dependent pairs
  (`some` and retained-field datatypes) reduce in types (`DepPairInType`).
- **Literal conversion:** A ground integer literal can use the selected
  `Num.fromInteger` through closed evaluation when no registered conversion
  applies. A negative literal at an abstract `Num` kind stays in a
  `NegativeLiteral` application. The solver reduces it at `Int`, `Word`,
  `Integer`, `Float`, or `Double` and checks the target platform. A
  standalone overloaded string uses closed readback or the opaque
  application of the exact selected worker, such as `pack` for `Text`.
- **Specialisation at `Natural`:** A `Num`-polymorphic function called at
  `Natural` reduces, as it does at `Int` (test `NaturalSpecialisedCall`).
- **Still open / boundaries:** A specialization at a user `Num` instance
  stays unreduced. For example, `addP (M 2) :~: M 3` reports GHC-70565,
  because the argument of a closed call must be a literal of a supported
  kind. `NegativeLiteral` stores its target kind
  and magnitude. A user instance reduction would also need evidence for
  the selected dictionary and its method result. Equal inputs to the
  same opaque string worker give equal indices. Different inputs require
  separate evidence.
- **Status:** Implemented for closed evaluation, bare and imported 0-ary
  constant unfolding, and dependent-pair calls (tests `NativeClosedCallInt`,
  `NativeListIntLiteral`, `DepPairInType`,
  `RoadmapFunctionPromotionConstant`,
  `RoadmapFunctionPromotionIntConstant`,
  `RoadmapFunctionPromotionImportedConstant`,
  `TopLevelConstantTypeMismatch`, `BareTopLevelConstant`,
  `BareTopLevelConstantImported`, `BareTopLevelConstantWithheldFail`,
  `BareTopLevelConstantNonTotalFail`,
  `RoadmapClosedTermEvaluatorWord`,
  `RoadmapClosedTermEvaluatorInteger`,
  `RoadmapClosedTermEvaluatorNumeralFirst`,
  `RoadmapClosedTermEvaluatorFromIntegral`, and
  `RoadmapPromoteLiteralsUserNumIf`, and `NaturalSpecialisedCall`). The items under **Still open /
  boundaries** remain open.

## L7. Homogeneous equality

- **Sources:** the ICFP 2017 specification paper uses a homogeneous
  equality. GHC issue #17368 tracks homogeneous equality in GHC.
- **Former limit:** the primitive equality `~#` in Core was
  heterogeneous, with kind
  `forall k1 k2. k1 -> k2 -> CONSTRAINT ZeroBitRep`.
- **Resolution:** Core primitive equalities `~#`, `~R#`, and `~P#` each
  bind one shared kind (`forall k. k -> k -> CONSTRAINT ZeroBitRep`).
  Heterogeneous intermediate solver equalities keep both endpoints
  during typechecking and split into a kind coercion plus a homogeneous
  coercion before Core output (see [CORE.md](CORE.md), section 5.1).
- **Status:** Implemented (tests `RoadmapHomogeneousEquality`,
  `HomEqUnliftedKindDeferred`).

## L8. Unlifted kinds and primitive results

- **Former limit:** inferred kinds of closed family parameters and results
  had sort `Type`. An equation could use a promoted constructor of an
  unlifted datatype when the declaration supplied its kind explicitly.
- **Resolution:** under `DependentTypes`, inference starts with a kind
  metavariable of sort `TYPE r` at each unannotated parameter and result.
  The equations constrain `r`. Kind generalisation defaults an
  unconstrained `r` to `LiftedRep`. See `Note [Unlifted kinds under
  DependentTypes]` in `GHC.Tc.Gen.HsType`. Open evaluation reads back
  supported primitive literals in the same form that the type checker
  uses for source literals. See `Note [Open primitive literal results]`
  in `GHC.Core.OpenWhnf`.
- **Coverage:** `RoadmapInferPromotedUnboxedKinds` checks unboxed tuple and
  sum type patterns, promoted unlifted datatypes and newtypes, and a
  kind-polymorphic identity family. `NativeOpenPrimitiveReadback` checks
  open results at `Int#`, `Word#`, `Char#`, `Float#`, and `Double#`. It
  also checks boxed `Float` and `Double` results, including the sign of
  zero returned through a primitive helper. The pair tests cover an ordinary
  decimal that desugars to a boxed literal and explicitly boxed negative
  zero. The checked pair equation leaves a `negate` call opaque.
  `NativePromotedUnboxedSumIface` checks matching through an interface,
  also with a sum field in an unlifted datatype or newtype. It checks
  source and Template Haskell spellings, ordinary sum syntax with
  `DependentTypes` disabled, and representation-polymorphic runtime
  binder diagnostics.
- **Sized primitive type literals:** Under `DependentTypes` and
  `ExtendedLiterals`, fixed-width sized primitive type literals (`Int8#`,
  `Int16#`, `Int32#`, `Int64#`, `Word8#`, `Word16#`, `Word32#`, and `Word64#`)
  use explicit `TyLit` and `IfaceTyLit` constructors with the same wrapping
  overflow semantics as `Int#` and `Word#`, and read back across interfaces
  and open evaluation (`SizedPrimTyLit`, `SizedPrimTyLitO2`).
- **Status:** Implemented.

## L9. Items deferred to upstream GHC or separate work

- **Internal AST unification and non-argument type syntax (`#25121`,
  `#24159`):** Merging `HsExpr` and `HsType` into one AST and allowing
  bare type syntax outside argument positions remain deferred to upstream
  GHC merges to avoid broad ecosystem and merge-conflict breakage (see IMPLEMENTATION-NOTES E3).
- **Invisible `@a` binders in pattern synonyms (`#27642`):** Tracked
  upstream in GHC.
- **Dependent Core formalization and termination modalities:** The
  mechanized soundness proof in `dependent-haskell-core` covers the core
  fragment; extending mechanization and termination-modality work beyond
  that kernel is tracked separately while Core Lint checks the compiler IR.

## L10. Promotion of a retained constructor: remaining shapes

- **Limit:** a retained constructor cannot appear in a type when it has a
  strict positional field, a class context, or, after a retained field, an
  implicit parameter or a constraint variable in its context. Examples:
  `MkT :: foreach (n :: Nat) -> !Int -> T` (GHC-83605) and
  `MkC :: Show b => b -> C` (GHC-28374). A data family instance cannot
  match a promoted retained constructor that carries equalities.
  Under `-XStrictData`, unannotated dependent `foreach` fields stay lazy so
  constructors with lazy or absent ordinary fields (such as `LTNat`, `LTNatA`,
  and `MkBox :: foreach (n :: Nat) -> ~(Vec n Int) -> Box`) promote cleanly
  (test `DependentStrictDataPromoteRun`), while genuine strict ordinary fields
  stay rejected (`PromotedRetainedStrictFail`) and independent retained fields
  continue to unpack (`UnpackRetainedWitness`).
- **Retained records:** Dependent Haskell98 records support one or more
  retained witness fields at any field position, including non-first and
  multi-witness records such as
  `data R = MkR { tag :: Bool, len :: Nat, vec :: Vec len Int }` and
  `data M = MkM { rows :: Nat, cols :: Nat, grid :: Grid rows cols }`.
  Each witness field must have a closed index, lifted newtype, or
  type-variable domain (it cannot depend on an earlier witness), must be
  mentioned by a strictly later field, and must appear in every constructor
  of the datatype. Later fields may mention only earlier witness fields;
  forward and cyclic field references fail with `GHC-45510`.
  Every shared witness gets a total selector with a checked closed source
  family, independent non-witness fields get ordinary selectors, and
  dependent payload fields get dependent `foreach` selectors (partial where
  a constructor omits that payload). A lazy record can also mix retained
  constructors with ordinary constructors that carry all shared witness
  fields. A constructor that omits a shared witness field, or a strict
  multi-constructor record whose constructors do not share the same witness
  set, fails with `GHC-83605` (for example,
  `data R = MkR { len :: Nat, vec :: Vec len Int } | MkS { other :: Int }`).
  Record construction accepts fields in any order when all witness fields
  are supplied. Record updates support updating independent non-witness
  fields, dependent payloads, subsets of witness fields, or all witness
  fields, and fail closed with `GHC-83605` when an updated witness leaves a
  dependent payload omitted without a proof of witness equality.
  Haskell98 dependent records work with `-XNoFieldSelectors`,
  `-XDuplicateRecordFields`, `-XStrictData` (with lazy or strict payloads),
  `OverloadedRecordDot`, `RecordWildCards`, Template Haskell reification
  and quotation, and inline `deriving anyclass` (tests
  `DependentRecordExtensionsRun`, `DependentRecordMultiWitnessRun`, and
  `DependentRecordMultiWitnessExtRun`).
  Unsupported clauses on a dependent record — `-XDatatypeContexts`,
  `-XStrict`, strict or `UNPACK` witness annotations, `CTYPE` pragmas, and
  inline kind signatures — report a dedicated `GHC-83605` error (tests
  `DependentRecordDatatypeContextFail`, `DependentRecordStrictExtFail`,
  `DependentRecordStrictWitnessFail`, and
  `DependentRecordMultiWitnessStrictFail`), and inline stock deriving
  reports `GHC-16437` (test `DependentRecordDerivingStockFail`).
- **Where:** `promotedRetainedConFields` and `promotedRetainedConTelescope`
  in `GHC.Core.DataCon`; data instance patterns in `GHC.Tc.TyCl.Instance`.
- **Workaround:** make the fields lazy, or use record syntax.
- **Status:** Open (test `PromotedRetainedStrictFail`). L1 and
  IMPLEMENTATION-NOTES C1, C3 and C5 describe the shapes that work.

## L11. Domains of retained binders

- **Resolution (lifted newtypes):** Lifted newtype domains work in `foreach`
  binders, retained constructor fields, dependent records, retained-result
  GADTs, constructed retained arguments, and fields of structural datatypes.
  An unbanged newtype pattern (`MkN x`, `~(MkN x)`) stays lazy and does not
  refine the index. Matching an inner algebraic constructor (`MkN Zero`,
  `MkN (Succ k)`) or adding a strict bang (`!(MkN x)`, `MkN !x`, or `-XStrict`)
  forces the value to WHNF and introduces the nominal branch proof
  (`w ~# 'MkN k` or `w ~# 'MkN 'Zero`). Representational `coerce` remains
  distinct from nominal index equality and cannot forge index proofs. Cyclic
  newtypes cannot refine or unwrap into structural fields.
  See `Note [Newtype domains for retained binders]` in `GHC.Core`.
- **Remaining limit:** a `foreach` binder or a retained field cannot have an
  unboxed domain (GHC-83605). A binder with domain `Type` works only in a
  complete value signature. A strictness or `UNPACK` annotation in a binder
  domain, such as `foreach (n :: !Nat)`, is a type error. A retained field that
  a later field type mentions stays boxed; see
  `Note [Unpacked ordinary fields in retained constructors]` in
  `GHC.Core.DataCon`.
- **Workaround:** box an unboxed domain in a lifted datatype or newtype. Use
  `TypeRep a` for a `Type` domain outside a value signature.
- **Status:** Partial — lifted newtype domains implemented (tests
  `NativeNewtypeRetainedSig`, `NativeNewtypeRetainedFieldCase`,
  `NativeNewtypeRetainedFieldIface`, `NativeNewtypeRetainedRun`,
  `NativeNewtypeNestedRetained`, `NativeNewtypeRefineRun`,
  `NativeNewtypeStrictRefineRun`, `NativeNewtypeLazyRefineFail`,
  `NativeNewtypeRetainedFieldMatch`, `NativeNewtypeCoerceFail`,
  `NativeNewtypeUnliftedFail`, and `NativeNewtypeCyclicResultFail`). Unboxed
  domains, `Type` outside complete value signatures, and binder strictness
  annotations remain open.

## L12. Positions that do not accept `foreach`

- **Limit:** GHC rejects `foreach` in these positions:
  - a kind, for example `forall (a :: foreach (b :: Bool) -> Bool). Proxy a`
    (GHC-43582);
  - most inferred binding types. A nonrecursive binding can infer a retained
    type from an imported function with a closed type and no outer
    constraints. The RHS can supply visible programmatic retained operands
    while another such binder remains. For a partial application, all free
    names in the RHS must be imported. Inferred type variables follow the
    usual visibility rules (`NativeProposal378Quantifiers`);
  - a type family constraint on a `foreach` index if the family does not
    reduce to a supported class predicate at that index, and a constrained
    family whose class domain cannot be abstracted over the index;
  - a dependent sum whose captured variables include a coercion variable, a
    duplicate name, or a binder of a non-lifted or leaked kind
    (`RetainedSumContext`; not currently reproduced).
    A dependent sum works in a function signature, a constructor field, a
    `let` signature, a class method signature, a closed type family
    equation and an expression annotation (test `DependentSumSites`);
  - a record field that a later field type mentions, in a `data`
    declaration with an unlifted, representation-polymorphic, constraint,
    kind-polymorphic, or unsupported arrow-kinded parameter (GHC-83605), or
    in a `data instance` (GHC-45510). A parameter of kind `Type -> Type` is
    supported along with `Type` and lifted data kinds.
  Some impredicative instantiations at retained types are also rejected.
- **Resolved positions:**
  - Equalities between retained function types whose eligible function-valued
    domains agree nominally (via type family axioms or in-scope Givens),
    including when the body uses or applies the binder (for example,
    `(foreach (g :: Nat -> Id Nat) -> Proxy' g -> Int) -> (foreach (g :: Nat -> Nat) -> Proxy' g -> Int)`
    and `Proxy' (g Z)`), are accepted (`NativeDepFunFnDomainEq`,
    `NativeDepFunFnDomainEqO2`), while unequal or representational-only
    newtype domains remain rejected (`NativeDepFunFnDomainEqFail`).
  - Complete expression type signatures with `foreach` (including
    function-valued retained domains) are accepted (`NativeForEachExprSigRun`,
    `NativeForEachExprSigRunO1`); partial `foreach` signatures remain
    rejected (`DependentPartialSigForeachFail`).
  - Local `SPECIALISE` pragmas on `foreach` functions (both single-signature
    and multi-signature forms, including function-valued domains) are
    accepted and serialize across interfaces without changing the interface
    format (`NativeForEachSpecialiseRun`, `NativeForEachSpecialiseRunO2`).
  - Higher-rank `forall` fields under `foreach` in data constructors, such
    as `MkD :: foreach (n :: Nat) -> (forall a. a -> Vec n a) -> D`, are
    accepted and excluded from constructor promotion
    (`NativeHigherRankConFieldRun`, `NativeHigherRankConFieldRunO1`).
  - Quantified constraints under `foreach` binders in function signatures
    and retained data constructors, such as
    `foreach (n :: Nat) -> (forall a. Eq a => Eq (Vec n a)) => ...` and
    `MkQCBox :: foreach (n :: Nat) -> (forall a. Eq a => Eq (Vec n a)) => Vec n Int -> Vec n Int -> QCBox`,
    are accepted and serialize across interfaces without changing the
    interface format (`NativeForEachQuantConstraintRun`,
    `NativeForEachQuantConstraintRunO2`,
    `NativeForEachQuantConstraintFail`). Type-level polytypes such as
    `BadPolyResult (forall a. a -> a) n` remain rejected
    (`RetainedConResultIndexBad`).
  - Dependent records with lifted non-`Type` data-kinded parameters, such as
    `data M (m :: Nat) = MkM { len :: Nat, vec :: Vec len Int }`, are
    accepted for lazy and strict records (`NativeNonTypeParamRecordRun`,
    `NativeNonTypeParamRecordRunO1`).
  - Type-level `case` is accepted in expression annotations, class method
    signatures, and lambda pattern signatures (`NativeTypeCaseExtraSitesRun`,
    `NativeTypeCaseExtraSitesRunO1`).
- **Where:** `GHC.Rename.HsType`, `GHC.Tc.Gen.HsType`, `GHC.Tc.Gen.Sig`,
  `GHC.Tc.Utils.Unify` and `GHC.Tc.Validity`.
- **Workaround:** give the binding a signature, or move the `foreach` to a
  value signature.
- **Status:** Open.

## L13. Pattern matching on retained values

- **Limit:**
  - A literal or constructor pattern on an opaque retained field, such as a
    retained `Int`, is rejected.
  - Some equation shapes need a variable or a wildcard for a retained
    argument. A strict prefix pattern before a retained context is rejected
    when later value patterns follow (`RetainedContextPattern`). Under
    `Strict`, an explicitly lazy variable or wildcard is accepted in a
    single-equation prefix. A result that needs a wrapper after the patterns
    is rejected
    (`RetainedResultWrapper`; not currently reproduced).
  - Single-row (`NestedConRetainedArg`) and multi-row
    (`NativeNestedRetainedLinear`, `NativeNestedRetainedLinearO2`) nested
    retained patterns before linear (`%1`) arguments are accepted when every
    row matches plain algebraic constructors in the leading column with no
    inner bangs and distinct constructor trees split cleanly left to right
    (identical trees share one linear dispatch branch). Overlapping trees
    (such as a variable paired with a constructor before any distinguishing
    constructor), inner bangs, retained-field constructors, and synthesized
    alternatives remain rejected (`NativeNestedRetainedLinearFail`).
  - A type-level `case` rejects nested patterns on constructors whose
    retained fields require post-field equality telescopes or are
    unpromotable (such as strict retained constructors).
  - The pattern-match checker can report a missing alternative that the
    branch cannot reach, when a Given mentions a family call such as
    `plus n m` (`Note [Kind-dependent variables of a dependent case]` in
    `GHC.Tc.Gen.Match`; not currently reproduced).
  - A record update of the shared witness in a mixed retained record is
    rejected (`RetainedRecordUpdate`). See L10 for the supported declarations.
  - Under `-XOverloadedLists`, GHC rejects list patterns such as `[]` and
    list literals such as `[1, 2]` on a `foreach (xs :: [a])` parameter
    (`GHC-83605`, test `DependentOverloadedListsForeachFail`). Because
    `IsList` is an open class (including overlapping instances or
    `-XRebindableSyntax`), `fromListN` and `toList` cannot safely be treated
    as syntactic list constructors for open retained indices. View patterns
    (`-XViewPatterns`) and or-patterns (`-XOrPatterns`) are rejected on
    `foreach` parameters (`GHC-83605`), although functions that use them
    certify in types (test `DependentSyntaxExtCert`).
- **Where:** `GHC.Tc.Gen.Match`, `GHC.Tc.Gen.Pat`, `GHC.Tc.Gen.HsType`
  (type `case`) and `GHC.Tc.Gen.Expr` (record update).
- **Workaround:** bind a retained field with a variable, and match the
  remaining arguments inside the constructor branch.
- **Resolved shapes:** Dependent `case` and equation refinement on promotable
  retained constructors giving `t ~ 'C fields` (`RetainedCaseRefine`,
  `RetainedRefineTotal`, `RetainedSortedRefine`), inline expression and `let`
  type annotations naming a dependent `case` scrutinee (`CaseBranchTypeAnn`,
  `CaseBranchTypeAnnO2`, `CaseBranchTypeAnnFail`), multi-equation retained
  matches over indexed GADTs, matches split across interior constraints
  (`RetainedInteriorConstraintMatch`), leading required `forall` binders
  before `foreach` matches (`RetainedLeadingReqForAllMatch`), retained
  constructor domains refined under Givens and type families
  (`RetainedGadtCastConArg`), nested retained constructor arguments
  (`NestedConRetainedArg`), nested patterns on promotable retained
  constructors in type-level `case` (`NativeNestedRetainedTypeCaseRun`,
  `NativeNestedRetainedTypeCaseRunO1`), and rule-checked
  `GHC.Internal.Base.build` list literals inside indexed-GADT functions at
  `-O1`/`-O2` (`GadtListLitO1Cert`) are implemented.
- **Local constructor aliases:** In `let h = Push g`, the coverage checker
  can use the constructor of `h` when it checks a match on `SameLen h`.
  This applies to direct, lazy constructor applications with variable
  fields. A new binding of `h` does not inherit the fact
  (`NativeLetAliasCoverage`, `NativeLetAliasCoverageFail`).
- **Status:** Open (remaining shapes above).

## L14. Calls in types that do not reduce

- **Limit:** these functions compile, but their calls stay opaque in types:
  - a match on a field whose index is computed, for example
    `f (Con _ ANil)` with `Con :: foreach (k :: Nat) -> Args (arity k) n -> Tm n`
    (explicit equality-binder telescopes, such as
    `Con :: foreach (o :: Op) -> (s ~ sortOf o) => Args (arity o) -> Tm s`,
    now build indexed source tables; see test `RetainedSortedDesc`);
  - an alias `g = f` that the simplifier creates at `-O1` for a non-indexed
    source table (late indexed source tables take desugared rows and preserve
    aliases; see test `DesugaredRowsCse`);
  - a mutually recursive group in which one function needs a result-case
    continuation (mutually recursive Type-valued large eliminations that pass
    size-change termination now certify, including indexed GADT domains and
    groups mutual with datatype declarations; see `MutualLargeElim`);
  - a function that calls a function without a table (see L2), if the boot
    file of its own module exports it. A module that imports the boot file
    can use the call in a type. GHC cannot tell the users of that type when
    the body changes, so the function gets no equations. This is an open
    limit of the recompilation check, not a rule of the language. See
    Note [Equations of functions in a boot file] in
    `GHC.Tc.Gen.SourceTable` (`DepRecompBootFunction`);
  - a recursive local function that captures non-logical runtime variables,
    has free type variables, sits under enclosing givens, or is called on an
    open rigid argument in its own lexical scope (`LargeElimLocalsRecFail`,
    `LocalRecClosureFail`). Top-level worker-wrapper functions with a local
    recursive `where` or `let` helper (such as
    `sz n = go n where go Z = Z; go (S m) = S (go m)` with open
    `sz (S n) :~: S (sz n)`) certify when no supplied outer parameter is
    captured or duplicated (`LocalWorkerWrapper`, `LocalWorkerWrapperFail`).
    Closed and logical-index-capturing monomorphic recursive local functions
    reduce on concrete arguments in their lexical scope (`LargeElimLocalsRec`,
    `LocalRecClosure`), and non-recursive local constructor wrappers reduce
    on open arguments (`LocalConstructorFunction`);
  - a large elimination that a GHCi `let` defines (a declaration works);
  - a local function in a module with `-XStrict` (including structural
    recursive functions such as `plus`), or a non-structural local function
    under `-fhpc` or a `SPECIALISE` pragma: GHC refuses it instead of using
    the opaque head (`TcRnNoSourceTable`, GHC-83865 or GHC-68947; compare L2).
    A soundness check causes this limit. Under these options the compiled
    code can disagree with the open evaluator, so GHC does not demote the
    function. See `Note [Fallback for uncertified local source functions]` in
    `GHC.Tc.Gen.SourceTable`. This is a design item, not a missing case
    (tests `NativeSameModSpecialisePlug` and `NativeSameModHpcReject`);
  - a constructor-building clause of a function whose datatype has strict
    fields under `-XStrictData` (for example, `plus (S n) m = S (plus n m)`
    stays stuck while `plus Z n = n` reduces), or a clause with a bang
    pattern on a variable, wildcard, tuple, or newtype (`-XBangPatterns`,
    tests `DependentBangPatternSoundnessFail` and `OpenWhnfNewtypeBangFail`).
    Open evaluation keeps neutral values under newtype wraps neutral so a
    newtype bang reduces on concrete constructors while staying stuck on a
    neutral variable, and still cancels wrap/unwrap pairs
    (`OpenWhnfNewtypeBang`, `OpenWhnfNewtypeBangO1`). Redundant bang
    patterns on already-strict data constructor, list, or literal patterns
    (such as `plusB !Z m = m; plusB !(S n) m = S (plusB n m)`) certify
    cleanly (test `DependentBangPatternConCert`);
  - a function whose equations use a constrained, existential, GADT, record,
    `NOINLINE`, partial, or uncertified view-pattern synonym
    (`-XPatternSynonyms`, `GHC-70566` or opaque). Constraint-free,
    non-existential unidirectional, implicit/explicit bidirectional, and pure
    certified view-pattern synonyms (both same-module and cross-module) expand
    from their Core matchers and builders before source-table certification,
    and active rewrite rules on expanded matchers or builders are rejected
    with `GHC-83605` (tests `NativePatSynSourceRun`, `NativePatSynSourceFail`);
  - a scoped dictionary method call when `-XIncoherentInstances` is enabled
    (`GHC-83865`); ground calls and per-instance `OVERLAPPING`/`OVERLAPPABLE`
    pragmas still reduce;
  - a multi-parameter class method whose result type parameter depends on a
    functional dependency (`-XFunctionalDependencies`, `GHC-70565` or
    `GHC-68947`);
  - a call of a function with a class constraint, such as
    `szN :: Show a => a -> Nat -> Nat`, when an argument is open
    (`szN True n :~: S n`, GHC-68947). A closed call reduces. Also a class
    method call as a retained index that a later type must reduce, and an
    instance method of the same module as a retained index (compare L5);
  - a function-valued argument that captures a retained term variable or
    needs lexical evidence. Calls such as `app (kon y) Z :~: y` and closed
    imported partial calls such as `app (kon Z) (S Z) :~: Z` work for
    in-scope type skolems or closed constructor operands when the callback
    elaborates to a checked partial closed family at a closed, unrestricted,
    unmatchable arrow kind. A match on a neutral callback result still
    stays stuck (test `ScopedOpenCallback`);
  - a call of an imported function without a source table, such as
    `Data.Char.toUpper`, `toLower`, `isDigit`, or `isSpace`, when an argument
    stays open (still mentions a free type variable or stuck type family).
    A closed call reduces (`toUpper 'a' :~: 'A'`), and an open call through a
    synonym parameter (`type Space (c :: Char) = isSpace c`,
    `Space ' ' :~: True`) or under a Given equality
    (`(c ~ 'q') => toUpper c :~: 'Q'`, `(toUpper c ~ uc, KnownChar uc)`)
    also reduces once rewriting grounds every argument to a closed,
    family-free value (tests `NativeClosedUninterpGiven`,
    `NativeClosedUninterpGivenO2`). Calls whose body is withheld, blocked by
    `-XSafe` or `-XExplicitLevelImports`, or exposed to an active untrusted
    rewrite rule stay stuck (tests `NativeClosedUninterpGivenFail`,
    `NativeClosedUninterpSafeFail`);
  - a synonym in a mutually recursive group that contains a class, when the
    synonym has no complete kind signature and its kind needs inference. For
    example, a group of `type S3 = Map (Either Dummy)`, a class `C` and
    `data Dummy = forall a. C a => Dummy a` reports GHC-83865
    (`Unmatchable` against `Matchable`). A group with only data
    declarations works. Kind inference for synonyms covers only a singleton
    group (`GHC.Tc.TyCl`). Give the synonym a complete kind signature.
  - a function that returns a value and matches a strict field that GHC
    cannot expand into boxed constructors. The table also declines unpacked
    fields, strict fields whose types reach themselves through strict fields,
    and expansions that exceed the case budget
    (`StrictFieldTermTableFail`);
  - a large elimination that matches a strict field whose values GHC cannot
    list: a field of a type variable, a function type, `Type` or `Int`, or a
    field whose type reaches itself through strict fields, as in
    `data SN = SZ | SS !SN`. GHC does not make the table, so a closed call
    such as `sn (SS SZ)` also stays opaque (`StrictFieldLargeElimFail`);
  - a large elimination whose catch-all rows need more than 256 rows after
    the expansion (`IndexedLargeElimExpandLimit`);
  - use of a term table in the module that defines the value function and
    declares the data family instance that it matches, when the early batch
    cannot check all remaining instances. A pending default or unsupported
    deriving declaration keeps the function in the later batch;
  - a same-module large elimination over a data family when an instance
    belongs to a class, has no constructors, has a context or CTYPE pragma,
    or uses a splice. A class instance or deriving declaration that depends
    on the family also keeps its instances in the later batch
    (`DataFamLargeElimLocalFail`);
  - a large elimination or value function whose domain is a data family
    application with no matching instance, such as `DF a` when the only
    instance is `DF Bool`;
  - a call to a local function that uses a partial signature or has an
    enclosing Given. A closed function in `let` or `where` can use a checked
    table for a call that reduces while checking its type. A nonrecursive,
    monomorphic function can capture several unrestricted logical indices.
    Each index must have a closed type. A pattern must bind it, and it must
    remain in scope at the call. A programmatic capture or recursion with
    a capture keeps the call opaque. A closed signed function that recurses on
    a field can reduce a head call or a single recursive path under promoted
    constructors. The supplied arguments must select an equation, and the
    result must contain no local table. A group with a signature that
    depends on a sibling must contain only singleton function groups and
    plain signatures. Several functions can share one signature.
    `Strict` does not use this path
    (`LargeElimLocals`, `LargeElimLocalsTerm`, `LargeElimLocalsRec`,
    `LargeElimLocalsCaptured`, `LargeElimLocalsRecFail`);
  - a class method that returns `Type` outside the supported instance case.
    A unary call with a unique, coherent, ground dictionary can use a
    certified method table. The instance can quantify type variables. Its
    context can contain ordinary classes without superclasses when the
    checked equations use none of the given dictionaries
    (`MethodLargeElimPoly`). The checked clauses must satisfy the ordinary
    large elimination rules. A rigid argument stays stuck when the clauses
    must inspect it (`MethodLargeElimStuck`).
    An incoherent instance stays opaque (`MethodLargeElimIncoherent`).
- **Resolved shapes:** A large elimination over an indexed datatype
  reduces: a constructor with a fixed index (`IndexedLargeElimGadt`), an
  existential (`IndexedLargeElimExist`), a closed index or other
  non-variable arguments of the domain (`IndexedLargeElimDomain`), a
  recursive call at another index (`IndexedLargeElimRec`), and a catch-all
  row after a row with a fixed index (`IndexedLargeElimCatchAll`). A
  constructor can fix the kind of an index, as `TI :: T Int` with
  `type T :: forall k. k -> Type` (`IndexedLargeElimKind`), the fields
  of a constructor can share an index that one field fixes
  (`IndexedLargeElimSibling`), and a field type can fix an index, as
  `Add :: E TI -> E TI -> E TI` (`IndexedLargeElimFixedField`). A
  constructor can have a retained field and a fixed index, as
  `RKS :: foreach (m :: Nat) -> RK (S m)`, and a row can match the value
  of the field (`IndexedLargeElimRetained`). A call on a rigid scrutinee
  stays stuck (`IndexedLargeElimGadtFail`, `IndexedLargeElimCatchAllStuck`,
  `IndexedLargeElimKindFail`, `IndexedLargeElimSiblingFail`,
  `IndexedLargeElimFixedFieldFail`, `IndexedLargeElimRetainedFail`). A
  large elimination can match a constructor with a strict field. The table
  forces the field, also when an earlier row matches the argument, so a call
  reduces only when the field is a constructor (`StrictFieldLargeElim`,
  `StrictFieldLargeElimFail`). A large elimination matches its rows from left
  to right, as the term does: a call reduces only when the term
  call does not look at a rigid variable first (`LargeElimLeftToRight`,
  `LargeElimLeftToRightFail`). A large elimination can match several
  arguments. It inspects the columns from left to right (`LargeElimColumns`,
  `LargeElimColumnsStuck`). All recursive calls must decrease the same
  matched argument. This argument can follow earlier constructor tests.
  A call can pass a nullary enumeration constructor as another argument
  (`LargeElimColumnsRec`). With `Strict`, every source row must
  match a constructor in every column (`LargeElimColumnsStrict`). In a
  multi-column table an explicit empty case can follow the productive rows
  (`LargeElimColumnsAbsurd`). A large elimination can match a parameter
  with a case expression, and it can use an as-pattern (`LargeElimCaseOf`,
  `LargeElimCaseOfFail`). Another module reduces the calls
  (`IndexedLargeElim`, `IndexedLargeElimO1`, `IndexedLargeElimO2`).
  A function that returns a value can also match a strict field. A call
  in a type stays stuck if the field is rigid. A call with a known field
  can reduce in the defining module and after import
  (`StrictFieldTermTable`).
  The domain of a large elimination can be a data family instance, such as
  `DF Bool` with `data instance DF Bool = DT | DU Bool`. Another module
  reduces the calls (`DataFamLargeElim`, `DataFamLargeElimFail`). A
  function with an explicit `Type` result can also reduce in the module
  that declares an eligible standalone instance. The family head can
  come from another module (`DataFamLargeElimLocal`,
  `DataFamLargeElimHead`). A value function can also match a resolved
  instance and publish a table for use from another module. For example,
  `DF Bool` and `DP (Maybe b)` can each have an instance that determines
  the constructors of the argument (`DataFamTermTable`). When the
  instance is imported, the term table can also reduce within the module
  that defines the function (`DataFamTermTableImportedInstance`). A local
  instance also works when the early batch can check all remaining instances
  and has no pending defaults. The batch can include attached stock `Eq` and
  `Show` for ordinary monomorphic enumeration datatypes
  (`DataFamTermTableLocal`, `DataFamTermTableStockDeriving`). After the family
  instances have been checked, a later batch can also include explicit
  standalone stock `Eq` and `Show` for those datatypes. The owner must be in
  the remaining group. The standalone instance cannot have a context or an
  overlap annotation (`DataFamTermTableStandaloneStock`).
  Polymorphic instantiation at a closed existential
  package whose payload mentions a stuck type family (for example
  `type HiddenH = exists (b :: Nat) | Flag (H b)`) is accepted without
  floating the witness out of scope (`ExistsStuckFamilyPayload`,
  `ExistsStuckFamilyPayloadO1`).
- **Where:** `GHC.Tc.Gen.SourceClosure`, `GHC.Tc.Gen.SourceTable`,
  `GHC.Tc.Gen.OpenTypeEval` and `GHC.Tc.Module`.
- **Status:** Open.

## L15. Closed evaluation and imported tables

- **Limit:**
  - A call that needs closed execution is an error in a typed quotation
    (GHC-70565, "Closed calls in types are only supported outside quotations
    and splices"). The same call in a signature outside the quotation works.
  - An imported function without a source table, such as `Data.Char.toUpper`,
    reduces only in a closed call. See L14.
  - A checked proof can return equality witnesses to a caller even when
    its interface has no reducible equation for the proof. For example,
    `andBool True b` reduces to `b` using its exported equation. Reducing
    the proof `andBoolSound True True Refl` in a type reaches the closed evaluator.
    That evaluator reports GHC-70565 for functions with retained binders.
    Match the returned witnesses on `Refl` to use the equalities in a term.
  - With `-XExplicitLevelImports` or `-XSafe`, GHC rejects closed calls in
    types, including same-module calls, with `GHC-70565` (tests
    `DependentExplicitLevelClosedFail` and `DependentSafeLocalClosedFail`).
    Calls with checked equations still work (test `DependentSafeOpenInfer`).
    Under `-Wunsafe` safe inference, a module that runs a closed call is
    inferred unsafe and reports the `GHC-70565` reason (test
    `DependentUnsafeClosedWarn`).
  - With `-XOverloadedStrings`, a string literal at a same-module `IsString`
    type fails (`GHC-83865` in type synonyms and `GHC-28914` in value
    signatures); imported `IsString` instances work.
  - The JavaScript external interpreter cannot run a closed call of the
    same module.
  - An importer's orphan rewrite rule on a boot-library function, such as
    `map`, is not checked against a closed call that the provider computed.
  - A package that is rebuilt in place, with the same unit id and ABI hash
    but a changed function body, can leave stale tables in its importers.
  - A module that nobody compiles again can keep a false proof. Let `Prover`
    prove `pick b :~: b` for each `b`, with `pick` from the module `Base`.
    Then only the body of `pick` changes. GHC refuses the old proof in three
    orders: `--make`, `ghc -c Prover.hs` again, and a replaced installed
    package (GHC-94237). GHC accepts it in a fourth order: compile `Base`
    again with `ghc -c`, do not compile `Prover` again, and compile a client.
    This happens at -O0, and at -O2 with `-fomit-interface-pragmas`.
    `GHC.Iface.DefinitionStamp` can record what a proof depends on, but
    ordinary proofs do not use it yet. If `pick` has no equations, a stamp
    covers only its declaration and not its compiled code. A stamp with the
    hash of the object file can close that case.
  - An installed proof can miss a new rewrite rule. Let the module `Q` be below
    an installed module `M` with a proof about a function `f` of a third module.
    `Q` gets its first user rule for a function of another module, and that rule
    is for `f`. GHC refuses the proof if it compiles `M` again. If somebody
    replaces only the package of `Q` and keeps its unit ID, GHC does not see that
    `M` is out of date. `M` records the modules that had such a rule when GHC
    compiled it, and `Q` was not one of them. See `Note [Rules that count for a
    module]` in `GHC.Iface.RuleScope`.
- **Where:** `GHC.Tc.Gen.ClosedEval` and `GHC.Tc.Gen.ImportedTable`.
- **Workaround:** rebuild the importers after an in-place rebuild. Use
  `--make`, or compile each importer again after a manual `ghc -c`.
- **Status:** Open.

## L16. Retained arguments

- **Limit:** A proof of an indexed type, such as `Lt k n`, must be a constructor
  tree, a variable bound by a logical arrow, or a constant of the same module. It
  cannot be the result of a call or a field of an ordinary value. The user guide
  shows what to write (`LogicalTypes`). A logical declaration can have no `forall`
  and no parameter of an indexed type.
  A direct logical equality argument requires `Refl` or a variable
  bound by a logical arrow. A checked named proof can supply the result of a
  checked declaration. To pass it as an equality argument, match on `Refl`
  and pass `Refl` in that branch. Without a logical equality parameter, a
  checked equality result signature supports at most one retained index.
  The type of a GHCi result cannot carry a runtime index
  from an earlier prompt binding out of the current command. Under
  `Strict`, an immediate lambda application needs an
  explicitly lazy variable or wildcard pattern to be a retained argument.
  A function-valued retained argument must be an
  unrestricted local function or a named unary function with checked
  equations. Under `-XLinearTypes`, a
  pattern-bound variable whose multiplicity is not `Many` cannot be passed
  as a retained argument (`GHC-83605`); a closed constructor or an outer
  `foreach (k %1 :: T)` binder is accepted (test `DependentLinearRetained`).
  Under `-XImpredicativeTypes`, higher-rank ground retained calls (such as
  contravariant callbacks `((forall a. foreach (n :: Nat) -> Vec n a -> Nat) -> r) -> r`)
  compile and run cleanly (`DependentImpredicativeHigherRankRun`,
  `DependentImpredicativeHigherRankRunO1`), while Quick Look still rejects
  unsupported impredicative instantiation at retained polytypes without an
  explicit signature (`GHC-83605`, test `NativeAlternatingBindersRankRejects`).
- **Resolved shapes:** Saturated applications of promotable retained
  constructors and ordinary constructors of unindexed types (such as
  `law (Node Z Leaf)` and `law (Leaf :: R)`), indexed retained constructors
  with post-field equality telescopes or computed result indices
  (`RetainedConArg`, `RetainedSortedConArg`, `RetainedSortedConArgRun`),
  direct checked-function calls such as the beta clause
  `Stepped (substE LZ e2 body) Refl` (`TerminatingStlcEval`), and
  intermediate `let`-bound indexed calls carrying `NativeLetAlias`
  equalities into dependent `case` refinement (`NativeLetIndexedCaseRun`,
  `NativeLetIndexedCaseRunO1`) are accepted as retained arguments.
  A dependent `case` can also match a source-table call that returns a
  single-constructor existential. This form has a boxed data result and
  uses the call's equality in the branch without transporting dependent
  captures or assumptions.
- With `DependentTypes`, a GHCi command can pass a value from an earlier
  prompt as a retained argument. For example, with
  `vreplicate :: foreach (n :: Nat) -> a -> Vec a n`, enter
  `print (toListVec (vreplicate count 'x'))` to consume the vector.
  To keep the vector for another command, define a constructor that stores
  both the index and the vector.

  ```haskell
  data Saved where
    Saved :: foreach (n :: Nat) -> Vec Char n -> Saved
  ```

  Enter `let saved = Saved count (vreplicate count 'x')` in GHCi. In a
  later command, `case saved of Saved n xs -> ...` brings both fields
  into scope. The type `Saved` hides `n` and allows the result to leave
  the command. GHCi rejects `let xs = vreplicate count 'x'` and
  `:type (vreplicate count 'x')` because the result type would refer to
  the index outside its scope. See test `NativeGhciLaterCommand`.
- **Status:** Open (remaining shapes above).

## L17. Compiler options and backends

- **Limit:** a module with native dependent Core rejects the JavaScript
  backend and Core simplification without a code-generating backend with
  `GHC-47213` (`NativeUnsupportedOptionFail`).
  An `INLINE` or `INLINABLE` pragma on an ordinary signature whose right-hand
  side contains unsupported retained Core (such as a scoped class-selector
  `ClassAppTy` call) is an error (`GHC-92256`, checked in
  `GHC.HsToCore.Binds`).
  `-flate-specialise`, `-fworker-wrapper-cbv` (`-fworker-wrapper-unlift`),
  `-fspec-eval-dictfun`, `-fwrite-if-simplified-core`, profiling options
  (`-prof`, `-fprof-auto*`, `-fprof-callers`, `-fprof-late*`, manual
  `{-# SCC #-}`), `-g` source notes, `latePlugin`, and opaque call
  refinement under `-fhpc`, `-prof`, or source notes are supported;
  same-module `-fhpc` source-equation certification keeps its soundness
  boundary from L14 (`NativeSameModHpcReject`).
- **Where:** `GHC.Driver.Main.Hsc`, `GHC.Driver.Main.Compile`,
  `GHC.Core.Opt.WorkWrap.Utils`, and `GHC.HsToCore.Binds`.
- **Status:** Partial (tests `NativeOptFlagsRun`,
  `NativeUnsupportedOptionFail`, `NativeSimplifiedCore`,
  `NativeSimplifiedCoreHydrate`, `NativeDependentProf`, `NativeWayProfLint`,
  `NativeOpaqueCallHpc`, `NativeTickHeadRetained`).

## L18. Template Haskell

- **Former limit:**
  - Typed quotations rejected `foreach` signatures, dependent `case` did not
    refine in quotations, constructor equations with later retained arguments
    rejected quotations, and untyped quotations rejected constructor patterns
    in `type let`.
  - `reify 'MkT` lost `ForEachT` binders on vacuous retained fields in
    `DataConI`, and `reify` rejected types containing scoped dictionaries
    (`ClassAppTy`) or unprobed term applications.
  - Template Haskell had no AST representation for `-XClassMethodHeaders` or
    for `-XModifiers` outside function arrows.
- **Resolution:**
  - **Quotations:** Typed and untyped quotations support `foreach` signatures,
    dependent `case` refinement, constructor equations with later retained
    arguments (via lexical aliasing through `tcExtendIdEnv2`, leaving quotation
    ASTs intact), and constructor patterns in `type let`.
  - **Reification:** `reify 'MkT` and `reifyType 'MkT` walk
    `dataConRepArgBinders` (`reifyDataConWrapType`) to preserve `ForEachT`
    binders, including vacuous, strict, and unpacked fields.
    `reify ''Sized` on a Haskell98 dependent record (including parameterized,
    strict/unpacked, and multi-constructor records) reifies to `RecC` with
    `IndexVarT` referencing the witness field's `Name`, matching declaration
    quotations and round-tripping through splicing (`DependentThReifyRetainedRecord`,
    `DependentThReifyRetainedRecordO2`).
    `reifyTypeInScopeWith` tracks in-scope retained terms, scoped dictionaries
    (`DepDictTy`), and class predicates so `ClassAppTy`, `TermAppTy`, opaque
    `TermVarTy`, and `T:f`/`U:f` applications reify to source syntax and splice
    back cleanly.
  - **Class method headers and general modifiers:** Backwards-compatible
    wrapper constructors `ClassMethodHeaderD` (`classMethodHeaderD`),
    `ModifiedD` (`modifiedD`), `ModifiedC` (`modifiedC`), and `ModifiedP`
    (`modifiedP`) support quoting, splicing (`GHC-50908` and `GHC-50909` on
    malformed wrappers), pretty-printing, `Lift`, `Data`, and `reifyClass`
    (including `DefaultSigD` and kind variables exposed by `reifyTyConBinders`).
    No interface format change is required.
- **Remaining boundary:** Genuine cross-stage retained index captures inside
  quotations and splices remain rejected with `RetainedStaging`
  (test `ThCrossStageIndexFail`). Reification of first-class existential types
  (`ExistsTy`), strict fields after a constructor telescope
  (`StrictFieldAfterTelescope`), and multiple modifiers on a single function
  arrow remain unsupported in Template Haskell.
- **Where:** `GHC.Internal.TH.Syntax`, `GHC.HsToCore.Quote`, `GHC.ThToHs`,
  `GHC.Tc.Gen.Splice`, `GHC.Tc.Gen.Match`, `GHC.Tc.Gen.HsType`, and
  `GHC.Tc.Validity`.
- **Status:** Implemented (tests `ReifyDataConForEach`, `NativeTHForEach`,
  `ThTypedQuotePlumbing`, `NativeTypeLetQuote`, `ThReifyRetainedApps`,
  `ThReifyRetainedAppsO2`, `ThRetainedConQuote`, `ThRetainedConQuoteO2`,
  `DependentThReifyRetainedRecord`, `DependentThReifyRetainedRecordO2`,
  `ThCrossStageIndexFail`, `ThClassMethodHeaders`, `ThClassMethodHeadersO2`,
  `ThModifiers`, `ThModifiersO2`, `ThBadClassMethodHeaderFail`, and
  `ThBadModifiedDeclFail`).

## L19. Existential types

- **Limit:** these parts of draft proposal #473 and of #523 are missing:
  - the implicit opening of `c /\ t` in every scope;
  - `Witness` applied to an expression;
  - an `exists` body of a kind other than `Type`;
  - substitution of `let`-bound variables in the type of a `let` expression;
  - the `@Pack` form with `(/\#)`;
- **Local patterns:** A singleton nonrecursive `let` can open a package
  with a boxed tuple, an ordinary list, a vanilla boxed data constructor
  or a vanilla lifted newtype constructor. Prefix, infix and record
  patterns can nest. In `let Just x = p in show x`, the lazy binding checks
  for `Just` when the body demands `x`. Extracting an equality proof can
  force the package separately. The witness stays within the `let`
  (`NativeExistsLazyProductLet`, `NativeExistsQualifiedOpen`,
  `NativeExistsQualifiedOpenFail`, `NativeExistsLazyEvidenceFail`).
- **Supported retained result indices:** A later type variable can appear
  under a type constructor, for example
  `AtM :: foreach (n :: Nat) -> forall (i :: Fin n) -> AtM n (Just i)`.
  When an index changes kind, GHC uses earlier nominal result equalities to
  transport its kind. The index must be the later variable or a monotype
  that mentions it. The witness stays within its declaring scope.
- **Workaround:** use `withEvidence`, `discardEvidence` or a `MkCPair`
  match to open a pair. Write `Pack @w` to give a witness.
- **Status:** Open. The users guide section on existential types lists
  the same items.

## L20. Visible `forall` in pattern synonyms

- **Former limit:** a pattern synonym signature could not have a context or a
  late existential after a value arrow (GHC-83607). Example:
  `pattern Context :: Int -> forall a -> Show a => a -> T a`.
- **Resolution:** `PatSynLateStep` records interleaved value arguments, late
  universals, late existentials, and late provided contexts in signature order
  (and serializes them in `.hi` under `hiVersion 86`). Late binders in the
  result are late universals (checked for injective determination by the
  result); late binders absent from the result are late existentials (checked
  for binding in the RHS pattern). Late provided contexts enter scope only for
  later argument patterns and the match body, not earlier arguments.
- **Remaining boundary:** a late universal binder that occurs in the result
  only under a non-injective type family (or whose kind mentions an
  existential) remains rejected with GHC-83607. L9 lists invisible `@a`
  binders.
- **Where:** `specs/vdq-pattern-synonyms.md`, section 3.1 and Q1.
- **Status:** Implemented (tests `PatSynLateSteps`, `PatSynLateStepsO2`,
  `PatSynVisForAllTh`, `PatSynVisForAllLateAmbiguous`,
  `PatSynVisForAllLateScopeFail`, and `PatSynVisForAllLateUnboundExFail`).

## L21. Boot and signature files

- **Former limit:** a type family with class constraints in its kind could
  not be declared in an `.hs-boot` file or a Backpack `.hsig` signature.
- **Resolution:** associated constrained type families, standalone open
  constrained type families, and closed or abstract constrained type
  families are accepted in `.hs-boot` files and Backpack `.hsig` signatures.
  `checkBootTyCon` compares standalone constrained family premises
  (`standaloneFamilyConstrainedKind_maybe`) as well as family flavours so
  mismatched constraints are rejected.
- **Where:** `GHC.Tc.TyCl` and `GHC.Tc.Module`.
- **Status:** Implemented (tests `ConstrainedFamBoot`,
  `ConstrainedFamHsig`, and `ConstrainedFamBootMismatchFail`).

## L22. The totality and positivity checks

- **Introduction:** `-ddump-totality` shows the verdict of each binding and
  each non-positive datatype. `-Wnon-positive-datatypes`,
  `-Wnon-total-bindings` and the group `-Wnon-total` warn about them.
  `-fwrite-totality` records the verdicts in the interface. A run over
  `dependent-libraries` at `-O1` finds 1442 of 2519 value bindings total.
  Every limit below gives the verdict that `-ddump-totality` shows for a
  minimal program. All verdicts are the same at `-O0` and `-O1` (except
  where a bullet says otherwise). The limits C1, C10 and C11 are design
  items. The others are open for a fix.
- **C1. An open type family in a field (design item).** An application of
  an open family, an abstract `.hs-boot` closed family, or a withheld
  imported source or uninterpreted table counts as an occurrence of every
  type constructor. The reason is sound: another module can add a
  `type instance` or hold hidden equations that give a negative occurrence.
  It also holds behind a container at an existential variable. The users
  guide documents the rule under `-Wnon-positive-datatypes`.

  ```haskell
  type family MorEq (a :: Type) (f :: a) (g :: a) :: Type
  newtype EqMor a (f :: a) (g :: a) = MkEqMor (MorEq a f g)
  data InitialMor a where
    MkInitialMor :: forall a (u :: a). (foreach (v :: a) -> EqMor a v u) -> InitialMor a
  ```

  `-ddump-totality`: `datatype EqMor: non-positive` and
  `datatype InitialMor: non-positive`. The same container at universal
  parameters is accepted.

  For a class, GHC moves this check to each instance, because the family
  reduces there. `Generic`, `Generic1` and `IsList` are such classes. An
  instance is not total if the type of its dictionary reaches an application
  of an open family that is still stuck, or an abstract `.hs-boot` datatype.
  The search goes through the constructors of datatypes and classes. It takes
  a superclass and a type-level lambda at their actual arguments. An instance
  of one of these classes is also not total when a datatype in its type
  contains the dictionary of another such class, or when its context has such
  a class (`TotalityOpenFamilyClass`, `TotalityOpenFamilyClassFail`,
  `TotalityLawfulInstances`, `TotalityLawfulInstancesFail`,
  `TotalityOpenFamilyModFail`, `TotalityOpenFamilyBootFail`).

  A declaration keeps the verdict of its own module. If `F ()` is stuck where
  `data D = D (F ())` is declared, `D` stays non-positive in a module that
  defines `F ()`, because a cycle can go through a third module
  (`TotalityLaterInstance`, `TotalityLaterInstanceFail`). To avoid this, define
  the instance in the module of the declaration or below it.

  An equation is a declaration too. It is non-positive if its right side has a
  stuck application of an open family outside a strictly positive position, as
  in `type instance F () = G () -> Void`. A cast that can use such an equation
  is unverified. Other equations of the same family do not matter. But an
  application that does not reduce, such as `F a`, can use each equation that
  matches, because a local equality can determine `a`.
  `type instance Elem (Maybe a) = Elem a` is accepted
  (`TotalityFamilyEquations`, `TotalityGenericStuckField`,
  `TotalityFamilyCycleFail`).
- **C2. An existential of a kind that can hold types, in an index-only
  position (resolved).** Promoted data constructors in strictly positive
  index positions (such as `PairView` and `Sorted`) are traversed
  structurally (`TotalityPromotedConPos`), and sealed equational-law
  existentials that never appear in `eq_spec`, `theta`, value-holding
  fields, or equalities naming universal parameters or concrete type
  constructors (such as `Assoc`, `SemigroupBundle`, `MonoidBundle`, and
  `SemiringBundle`) are accepted (`TotalitySealedLawPos`,
  `TotalitySealedLawPosO2`). Higher-kinded existential self-application
  encodings exposed through `eq_spec`, universal parameters, transitive
  existential chains, value-holding containers, or negative recursive
  container instantiations stay rejected (`TotalityPositivityIndexFail`,
  `TotalitySealedLawPosFail`).
- **C3. An indexed type with an existential index in the recursive
  occurrence and a parameter left of an arrow (resolved).** A recursive
  constructor field may pass a family-free, first-order generative strict
  subterm of the constructor's GADT `eq_spec` right-hand side into a
  parameter that occurs negatively in another constructor (such as `HC`
  with `HCFn` and `HCMapMaybe`), because nominal equality decomposes
  generative constructors injectively and strictly bounds the type depth
  (`TotalityIndexedRecPos`, `TotalityIndexedRecPosO2`). Direct negative
  recursion, equality-linked existentials, higher-kinded existential growth,
  type-family erasure, unbounded existentials, and negative recursive
  container instantiations stay rejected (`TotalityIndexedRecPosFail`).
- **C4. The type-level form of `absurd` in a closed family (resolved).**
  Equationless user closed type families, non-withheld uninterpreted term
  families (such as `Data.Void.absurd`), and local empty-equation certified
  source tables (such as a local `myAbsurd :: Empty -> a`) are no longer
  treated as opaque (`TotalityEmptyFamilyPos`). Open families, abstract
  `.hs-boot` closed families, withheld imported tables, and recursive or
  risky arguments inside empty families stay rejected
  (`TotalityEmptyFamilyPosFail`, `TotalityEmptyFamilyPosAttackB`,
  `TotalityAbstractClosedFail`).
- **C5. Derived `Eq` instances are not total (resolved).** Derived `Eq`
  instances with multiple constructors and recursive fields now verify as
  total (`TotalityDerivedEq`). Derived `Show` instances remain `unknown`.
- **C6. Structural recursion under an equality constraint (resolved).**
  Equality-evidence bindings no longer hide structural parameters from the
  size-change checker (`TotalityEqConstraintRec`).
- **C7. A recursive call with a rebuilt GADT node that has an equality
  field (resolved).** Rebuilt GADT constructor nodes preserve subterm
  relationships across equality fields (`TotalityGadtRebuild`).
- **C8. Coverage with a `foreach` index of an empty type (resolved).**
  Empty-type `foreach` coverage now aligns with pattern-match exhaustiveness
  (`TotalityForeachCoverageFail`).
- **C9. Verdicts of boot-library functions (acyclic `.hs-boot` resolved;
  remaining partial/IO/Show bindings stay `unknown`).**
  - Acyclic `SOURCE` (`.hs-boot`) totality dependencies are recorded as
    `VerdictTotalPendingBoot` in `.hi` and discharged against real interfaces
    via cycle-checked DFS (`TotalityBootAcyclic`, `TotalityBootAcyclicO2`),
    eliminating all `source-import` unknowns in `ghc-internal` while rejecting
    cycles and propagating upstream assumptions (`TotalityBootCycleSelfFail`,
    `TotalityBootCycleCFail`, `TotalityBootDoubleFail`,
    `TotalityBootAssumeFail`).
  - Per-method dictionary footprints are tracked across functions,
    parameterized instances, and superclass chains, so calls such as
    `fromIntegral @Int @Integer`, `subtract @Int`, and `fmap` through
    `Monad IO` are `total` even when unrelated methods in those dictionaries
    are partial.
  - Primitives and instances that perform effects or partial operations
    (`IO`/`STM` monad binds, `TVar` ops, `Show Int`/`Show Bool`,
    `uncheckedShiftL#`) remain `unknown` unless bounded with `TRUSTED`.
- **C10. Productivity of unsized streams.** The checker treats this
  `Stream` type as inductive. It can verify a consumer that recurses on
  the tail, such as `countS (Cons _ xs) = 1 + countS xs`. The recursive
  call in `repeatS` has no smaller argument.

  ```haskell
  data Stream a = Cons a (Stream a)
  repeatS x = Cons x (repeatS x)
  ```

  GHC reports `repeatS: unknown (recursion does not decrease)`. Writing
  the producer with `GAcoDTs` observations alone gives the same verdict.
  With `SizedTypes`, a delayed tail can call the producer at a smaller
  size. GHC reports that producer as `productive` and rejects a `TOTAL`
  claim for a call at the same size. See the [sized stream example](../users_guide/exts/gacodts.rst)
  and `GAcoDTsSizedRecursion`.
- **C11. Reviewing and recording trusted boundaries (resolved).**
  Under `-XDependentTypes`, unified `{-# TRUSTED ... #-}` pragmas record
  reviewed boundaries in interfaces without weakening `{-# TOTAL f #-}`
  (which remains strictly assumption-free):
  - Per-binding `{-# TRUSTED f #-}` marks a top-level binding or foreign
    import as `total assuming TRUSTED (f)` (explicit `{-# PARTIAL f #-}`
    still overrides to `not total`).
  - Per-datatype `{-# TRUSTED T #-}` bypasses strict positivity rejection and
    propagates `TRUSTED (T)` across fields, pattern matches, constructors,
    casts, and `.hi`.
  - Module-header `module M {-# TRUSTED #-} where` uniformly trusts top-level
    bindings, foreign imports, and local instances (except explicit `PARTIAL`)
    while marking only non-positive local datatypes as `TRUSTED` (strictly
    positive datatypes in `M` stay clean).
  - Opt-in `-Wtrusted-pragmas` (`GHC-92845`) and `-Wterminating-pragmas`
    (`GHC-92843`) are grouped under `-Wtotality-pragmas` (`TotalityTrustedOk`,
    `TotalityTrustedTotalFail`, `TotalityPragmasGroupFail`).
- **C12. Primitive operations and wired-in Ids (mostly resolved).** Total
  pure primops (`sizeofArray#`, `sizeofByteArray#`, `realWorld#`, `runRW#`,
  non-zero/non-`-1` literal `quotInt#`/`remInt#`, `isTrue#`) are classified
  as total (`TotalityPrimOps`); genuinely partial/unchecked primops
  (`chr#`, `uncheckedShiftL#`, `uncheckedIShiftRA#`) remain `unknown`.
- **C13. A field that calls a function whose argument type is indexed
  (resolved).** Non-withheld uninterpreted term families for total functions
  over indexed arguments (such as `constI :: forall {n :: N} {a}. a -> F n -> a`,
  both local and imported) are no longer treated as opaque in positivity
  checking (`TotalityEmptyFamilyPos`), while withheld bodies stay opaque
  (`TotalityEmptyFamilyPosAttackB`).
- **C14. Smaller findings (resolved / clarified).**
  - Instances with an `Unsatisfiable` context are handled cleanly
    (`TotalityUnsatisfiable`, `TotalityUnsatisfiableO1`).
  - `-Wterminating-pragmas` and `-Wtrusted-pragmas` report only verified
    assumption-carrying verdicts (`TotalityPragmasGroupFail`).
- **C15. Evidence that decides type equality at run time (open).** A field
  can quantify over a type `a` together with evidence about `a`:

  ```haskell
  data T = L | C (forall a. Typeable a => a -> T)
  h x = case cast x of { Just t -> t; Nothing -> L }
  ```

  `T` is strictly positive, and `g (C f) = g (f (C f))` decreases. But `cast`
  finds out that `a` is `T`, so `h` returns its argument and `g (C h)` loops.
  Positivity cannot see this. GHC rejects `g (C h)` only because `TypeRep` is
  non-positive and `cast` is not verified as total. Before `Typeable`, `cast`
  or `eqTypeRep` becomes total, the checker needs a rule for such evidence.
  `TotalityTypeEqualityEvidenceFail` keeps the program rejected.
- **C16. `Data` and `Exception` are not strictly positive.** A class counts
  as a record of its superclasses and methods. `gfoldl` takes a function with
  the constraint `Data d`, so `Data` occurs to the left of an arrow.
  `fromException` takes a `SomeException`, which holds an `Exception`
  dictionary. So the instances of both classes, and the functions that match
  or build a `SomeException`, are `unknown`.
- **C17. An abstract type of an `.hs-boot` file.** A datatype that uses such a
  type to the left of an arrow, as in `data T = C (K -> Int)`, is non-positive
  in its own module, because the definition of `K` can hold `T`. GHC accepts
  `T` again in a module that sees the definition, if it is harmless. A strictly
  positive occurrence, as in `data T = C K`, is accepted
  (`TotalityBootAbstract`, `TotalityBootAbstractFail`).
- **C18. A step that takes a type constructor out of a type.** A match that
  concludes `f ~ h` from `t () ~ N ()` or from `Compose f g a ~ Compose h k a`
  makes the binding unverified, because such a step gives Russell's paradox
  without recursion. `outer` and `inner` of `Data.Type.Equality` contain it. A
  closed family that does the same, as in `Arg (t x) b = t b`, counts as an
  opaque family in the positivity check, and a cast that can use such an
  equation of any family is unverified. Steps to a part that is not larger than
  the whole stay verified: `[a] ~ [b]` gives `a ~ b`, and
  `Compose f g ~ Compose h k` gives `f ~ h`. An equation that gives only a field
  type of a positive datatype stays verified too, as the derived
  `Rep (Alt f a)` does (`TotalityLargeProjection`, `TotalityGenericHigherKind`,
  `TotalityLargeProjectionFail`, `TotalityLargeProjectionDiagFail`). The check
  rejects more than is known to be necessary. `from1` and `to1` of `Compose` and
  `:.:` are unverified, because their `Rep1` applies `f` to `Rec1 g`, which no
  field does, and the instances are polymorphic in the kind of the last
  argument. A named product pattern in a type-level `let`, as in
  `let (Grid a b) = g in ...`, is unverified if the kind `Grid` holds types.
  A possible relief: at a data kind, only a type with a promoted constructor at
  its head can be split, and a step out of a promoted constructor is harmless.
- **Where:** `GHC.Tc.Gen.Totality`.
- **Status:** Open (design items C1 and C10, remaining partial/IO/Show
  bindings in C9, unchecked primops in C12, and the rule for type-equality
  evidence in C15).

## L23. Interactions with other GHC extensions

- **Implied bundle:** `-XDependentTypes` implies its 13 companion extensions
  through `GHC.Driver.Flags.impliedXFlags` (`GADTs`, `DataKinds`, `PolyKinds`,
  `TypeOperators`, `RankNTypes`, `ScopedTypeVariables`, `TypeApplications`,
  `TypeAbstractions`, `StandaloneKindSignatures`, `EmptyCase`, `Modifiers`,
  `RequiredTypeArguments`, and `ExplicitNamespaces`).
  `GHC.Driver.Session.setDependentTypesBundle` enables default source-equation
  output. Extension hints for those extensions list `DependentTypes`.
- **Language editions:** `-XGHC2024 -XDependentTypes` is the primary baseline
  (test `Ghc2024DependentBaseline`). Under `-XGHC2021` (test
  `Ghc2021DependentBaseline`), `-XHaskell2010`, and `-XHaskell98`, type-level
  `\case` requires `-XLambdaCase`. Under `-XHaskell98`, empty datatypes
  require `-XEmptyDataDecls`. Under `GHC2024` and `GHC2021`, `-XStarIsType`
  stays on, so type-level `(*)` requires `-XNoStarIsType`.
- **Deriving:** Stock deriving (`Eq`, `Ord`, `Show`, `Read`, `Functor`,
  `Foldable`, `Traversable`, `Generic`, `Data`, and `Lift`) rejects retained
  constructors (`GHC-16437`, reporting existential type variables; test
  `DependentRecordDerivingStockFail`). For `some` fields, `Generic` works
  while `Functor`, `Data`, and `Lift` fail; for `exists` fields, stock
  `Generic`, `Data`, `Lift`, and `Functor` fail. Both inline and standalone
  `deriving anyclass` work on dependent records (test
  `DependentRecordExtensionsRun`). `GeneralizedNewtypeDeriving` and
  `DerivingVia` work on GADTs indexed by promoted functions (test
  `DependentSyntaxExtCert`).
- **Numeric and rebindable syntax:** Under `-XRebindableSyntax`, type-level
  `if` uses the in-scope `ifThenElse` (test `DependentSyntaxExtCert`).
  Built-in `Int`, `Word`, and `Integer` type numerals ignore custom
  `fromInteger`, and retained `Int` numerals reject custom `fromInteger` with
  `GHC-83605` (test `DependentRebindableRetainedIntFail`). Under
  `-XNumDecimals`, scientific literals such as `1e2` always have kind `Double`
  in types.
- **Partial type signatures:** GHC rejects wildcards (`_`, `_k`, and `_ =>`)
  in any `foreach` signature (`GHC-83605`, test
  `DependentPartialSigForeachFail`). Partial-signature elaboration allocates
  mutable outer metavariables and routes through `tcPolyInfer`, which cannot
  infer `foreach` signatures or scope wildcards over retained indices.
- **Typeable and `StaticPointers`:** `foreach`, `some`, and `exists` types do
  not have built-in `Typeable` instances (`GHC-39999`), so `static` cannot
  wrap a `foreach` function. Supporting `Typeable` for `DepFunTy` or
  `ExistsTy` requires new `TypeRep` and `KindRep` binder constructors in
  `ghc-internal` (an ABI change).
- **Unboxed sums with `-XNoListTuplePuns`:** Under `-XNoListTuplePuns`,
  unboxed tuple kinds `(# a, b #)` remain accepted under `-XDependentTypes`.
  Unboxed sum kinds require `Sum<n>#` from `GHC.Types` (`GHC-52943`, test
  `DependentUnboxedUnliftedExtLit`).
- **`TypeData`:** `type data` types work with type `case` and erased `forall`,
  and are rejected as `foreach` domains (`GHC-83605`, test
  `DependentTypeDataForeachFail`).
- **Matchability in the kind of a datatype:** A supplied argument fixes an
  inferred or specified matchability of the datatype kind when the kind of
  the argument mentions the matchability, as in
  `type S :: forall (m :: Matchability). (Bool %m -> Bool) -> Type` or
  `type P :: forall {m :: Matchability}. Proxy (Bool %m -> Bool) -> Type`.
  This also holds for a constructor with a `foreach` binder (tests
  `RetainedConMatchabilityKind`, `DatatypeKindMatchability`). An unsigned
  retained record can infer a higher-order parameter kind from its fields
  and quantify over the matchability. An unannotated parameter in a
  retained GADT constructor can still default the arrow matchability.
  A datatype kind signature makes that choice explicit.
- **Matchability in a partial synonym application:** A higher-order
  argument's expected kind can fix an inferred matchability in a
  remaining parameter kind. This uses the unsaturated type families
  extension. A specified binder uses the existing default or a written
  type argument (`SynonymInferredMatchability`,
  `SynonymSpecifiedMatchability`).
- **Status:** Open (tests `Ghc2024DependentBaseline`,
  `Ghc2021DependentBaseline`, `DependentDeepSubsumptionRun`,
  `DependentImpredicativeRun`, `DependentImpredicativeHigherRankRun`,
  `DependentImpredicativeHigherRankRunO1`, `DependentStrictDataPromoteRun`,
  `DependentRecordExtensionsRun`, `DependentThReifyRetainedRecord`,
  `DependentThReifyRetainedRecordO2`, `DependentBangPatternConCert`,
  `DependentLinearRetained`, `DependentUnboxedUnliftedExtLit`,
  `DependentSyntaxExtCert`, `DependentSafeOpenInfer`,
  `DependentLinearForeachPprFail`, `RetainedConMatchabilityKind`,
  `DatatypeKindMatchability`, and the
  extension-interaction failure tests).

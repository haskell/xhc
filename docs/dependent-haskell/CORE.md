# Dependent Core Specification

This document specifies GHC's typed Dependent Core intermediate language. It defines the Core syntax, context and relevance rules, kinding judgments, homogeneous coercion typing, expression typing with graded multiplicities, `GHC.Core.Lint` enforcement, source-equation certification, interface serialization, and erasure to STG.

## 1. Overview and Design Sources

Dependent Core extends GHC's System FC intermediate language with retained dependent functions (`DepFunTy`), scoped class dictionary binders (`DepDictTy`), erased first-class existentials (`ExistsTy`), runtime term-variable and call indices (`TermVarTy`, `TermAppTy`, `ClassAppTy`), explicit matchability annotations (`Matchability`), and homogeneous primitive equality types (`~#`, `~R#`, `~P#`).

The design follows these sources in priority order:

1. GHC Proposal #378 (*Design for Dependent Types*), accepted GHC proposals #242 (Matchability) and #281 (Required Type Arguments), draft GHC Proposal #473 (First-Class Existentials), and GHC issue #17368 (Homogeneous Equality).
2. Richard Eisenberg's PhD thesis (2016, Chapter 5 — Pico) and the ICFP 2017 specification paper (*System DC*), extended with role-aware dependent coercions (*System DR*, ICFP 2019) and graded multiplicities (*GraD*, POPL 2021).
3. Standard dependent type theory conventions (telescopic contexts, canonical index forms, and call-by-need ANF transport).
4. Direct verification against the compiler implementation (`compiler/GHC/Core/Lint.hs`, `GHC.Core.TyCo.Rep`, `GHC.Core.Coercion`, `GHC.Core.DataCon`, `GHC.Core.Dependent`, `GHC.Builtin.CoercionRules`) and the mechanized soundness formalization at `https://github.com/TharkunAB/dependent-haskell-core`.

## 2. Core Syntax

The grammar below follows `GHC.Core.TyCo.Rep`, `GHC.Core`, and `GHC.Core.DataCon`.

### 2.1 Roles, Matchability, Visibility, and Multiplicity

```text
Role            ρ  ::= N | R | P                           -- Nominal, Representational, Phantom
Matchability    μ  ::= M | U | τ                           -- Matchable, Unmatchable, or type of kind Matchability
ForAllVis       vf ::= Inferred | Specified | Required     -- ForAllTyFlag (erased quantifier visibility)
DepFunVis       vd ::= DepFunVisible | DepFunInvisibleSpec s  -- foreach -> | foreach .  (s ::= SpecifiedSpec | InferredSpec)
ExistsFlag      ef ::= ExplicitExists | ImplicitExists     -- exists . | existential constraint form
FunTyFlag       af ::= FTF_T_T | FTF_T_C | FTF_C_T | FTF_C_C
Multiplicity    π  ::= 0 | 1 | Many | τ                    -- Type of kind Multiplicity (0 only at type/coercion level)
LeftOrRight     lr ::= CLeft | CRight
```

### 2.2 Types and Kinds

Dependent Core uses a single syntactic category for types and kinds (`Type` in `GHC.Core.TyCo.Rep`):

```text
Type, Kind  τ, κ ::=
    | a                                                    -- TyVarTy a        (erased type variable)
    | TermVarTy b                                          -- TermVarTy b      (lexical runtime Id index)
    | TermAppTy f τ                                        -- TermAppTy f arg  (scoped runtime call index)
    | ClassAppTy sel insts (TermVarTy d) τ κ               -- ClassAppTy       (scoped class-method call index; insts :: [Type])
    | T τ_1 ... τ_n                                        -- TyConApp T tys   (datatype, promoted DataCon, TyFam, T:f, U:f)
    | τ_1 τ_2                                              -- AppTy t1 t2      (higher-order type application)
    | FunTy af μ π τ_1 τ_2                                 -- Arrow with flag, matchability μ, multiplicity π
    | ForAllTy μ (a :_{vf} κ) τ                            -- Erased type/coercion quantifier with matchability μ
    | DepFunTy vd (b :_π τ_1) τ_2                          -- Retained dependent function (foreach (b :: τ_1) ->/. τ_2)
    | DepDictTy (d : τ_1) τ_2                              -- Scoped class dictionary binder
    | ExistsTy ef (a : κ) τ                                -- Erased first-class existential (exists (a :: κ). τ)
    | lit                                                  -- LitTy (Nat, Symbol, Char, Int#, Word#, ByteArray#, Float#, Double#)
    | τ |> γ                                               -- CastTy ty co     (nominal kind cast)
    | CoercionTy γ                                         -- CoercionTy co    (coercion embedded as type argument)
```

Shorthand notation used in rules:

- `τ_1 ->_{μ,π} τ_2` denotes `FunTy FTF_T_T μ π τ_1 τ_2`.
- `∀_μ (a : κ). τ` denotes `ForAllTy μ (Bndr a vf) τ`.
- `Π_{vd} (b :_π τ_1). τ_2` denotes `DepFunTy vd b τ_2` where `b` has type `τ_1` and multiplicity `π`.
- `∃ (a : κ). τ` denotes `ExistsTy ef a τ`.
- `Type` denotes `TYPE LiftedRep` (`liftedTypeKind`), and `Constraint` denotes `CONSTRAINT LiftedRep`.

### 2.3 Coercions

```text
MCoercion   mγ ::= MRefl | MCo γ

CoSel       cs ::= SelTyCon i ρ                            -- Project i-th TyCon argument at role ρ
                 | SelFun (SelMatch | SelMult | SelArg | SelRes)
                 | SelForAll (SelFAMatch | SelKind)        -- Project ForAllTy matchability or binder kind

Coercion    γ  ::=
    | Refl τ                                               -- Nominal reflexivity
    | GRefl ρ τ mγ                                         -- Generalized reflexivity with optional nominal kind coercion
    | TyConAppCo ρ T [γ_1, ..., γ_n]                       -- Type-constructor congruence
    | AppCo γ_1 γ_2                                        -- Type-application congruence
    | TermAppCo f γ                                        -- Scoped runtime-call argument congruence (Nominal)
    | DepFunCo vd_1 vd_2 b mγ_dom γ_body                   -- Dependent-function congruence and visibility conversion
    | ForAllCo vf_1 vf_2 γ_μ (a : mγ_κ) γ_body             -- Quantifier congruence (kind, matchability, visibility)
    | FunCo ρ af_1 af_2 γ_μ γ_π γ_1 γ_2                    -- Arrow congruence
    | CoVarCo c                                            -- Coercion variable occurrence
    | HoleCo h                                             -- Solver coercion hole (eliminated before Core output)
    | AxiomCo ax [γ_1, ..., γ_n]                           -- Type-family, newtype, or built-in CoAxiomRule
    | UnivCo prov ρ [γ_dep...] τ_1 τ_2                     -- Phantom, proof-irrelevance, plugin, sub-multiplicity, zapped, or canonical coercion
    | SymCo γ                                              -- Symmetry
    | TransCo γ_1 γ_2                                      -- Transitivity
    | SelCo cs γ                                           -- Projection from TyConApp, FunTy, or ForAllTy
    | LRCo lr γ                                            -- Left/right decomposition of Matchable AppTy
    | InstCo γ γ_arg                                       -- Quantifier instantiation
    | KindCo γ                                             -- Kind extraction
    | SubCo γ                                              -- Role weakening from Nominal to Representational
```

### 2.4 Expressions, Alternatives, and Contexts

```text
Expr        e  ::=
    | x                                                    -- Var x            (term variable or DataCon worker)
    | lit                                                  -- Lit l            (primitive or boxed literal)
    | e_1 e_2                                              -- App e1 e2        (value, Type τ, or Coercion γ argument)
    | λb. e                                                -- Lam b e          (TyVar, CoVar, or value/dict Id binder)
    | let b = e_1 in e_2                                   -- Let (NonRec b e1) e2
    | letrec { b_i = e_i } in e                            -- Let (Rec [(bi, ei)]) e
    | case e of b :: τ_res { alt_1; ...; alt_m }           -- Case scrut case_bndr res_ty alts
    | e |> γ                                               -- Cast e co        (Representational cast)
    | Tick t e                                             -- Tick tickish e
    | Type τ                                               -- Type argument wrapper (argument position only)
    | Coercion γ                                           -- Coercion argument wrapper (argument position only)
    | Pack τ_pkg τ_wit e                                   -- Pack (∃ a. τ) wit payload
    | Unpack (a, x :_π τ_x) = e_1 in e_2                   -- Unpack witness payload package body

Alt         alt ::=
    | DataAlt K [b_1, ..., b_k] -> e                       -- Constructor match (with optional trailing virtual CoVar)
    | LitAlt lit -> e                                      -- Unlifted literal match
    | DEFAULT [] -> e                                      -- Standard wildcard match
    | DEFAULT [c] -> e                                     -- Native index alias match (c :: TermVarTy b ~# idx)

Context     Γ  ::=
    | ·                                                    -- Empty context
    | Γ, a : κ                                             -- Erased type variable
    | Γ, c : τ_1 ~_ρ τ_2                                   -- Coercion variable (homogeneous endpoints)
    | Γ, x :_π τ                                           -- Runtime value variable (ordinary or retained index)
    | Γ, d :_dict C τ_1 ... τ_n                            -- Scoped class dictionary variable
```

## 3. Contexts, Relevance, Index Domains, and Constructor Telescopes

### 3.1 Context Well-Formedness (`Γ ⊢ ok`)

A context `Γ` is an ordered telescope. Each binder is checked in the prefix to its left, and duplicate binder uniques are forbidden.

```text
  -------- (Ctx-Empty)
   · ⊢ ok

   Γ ⊢ ok    Rel(Γ) ⊢ κ : TYPE r  (or CONSTRAINT r)    a ∉ dom(Γ)
  ---------------------------------------------------------------- (Ctx-TyVar)
                           Γ, a : κ ⊢ ok

   Γ ⊢ ok    Rel(Γ) ⊢ τ_1 : κ    Rel(Γ) ⊢ τ_2 : κ    c ∉ dom(Γ)
  --------------------------------------------------------------- (Ctx-CoVar)
                    Γ, c : τ_1 ~_ρ τ_2 ⊢ ok

   Γ ⊢ ok    Rel(Γ) ⊢ τ : TYPE r    Rel(Γ) ⊢ π : Multiplicity    x ∉ dom(Γ)
  --------------------------------------------------------------------------- (Ctx-Id)
                             Γ, x :_π τ ⊢ ok
```

Every `CoVar` in `Γ` is homogeneous: `τ_1` and `τ_2` share a single kind `κ`. Because `lintTyCoBndr` checks `isTYPEorCONSTRAINT (typeKind κ)`, an erased `TyVar` can carry an unlifted kind such as `Int#`, `Word#`, `Float#`, `Double#`, or `ByteArray#` (`Note [Unlifted kinds under DependentTypes]` in `GHC.Tc.Gen.HsType`).

### 3.2 Relevance Discipline (`Rel(Γ)`)

Types and coercions are erased at runtime. Following Pico and GraD, all type and coercion judgments use the relevance projection `Rel(Γ)`:

- Every runtime variable `x :_π τ` in `Γ` is available inside types and coercions at multiplicity `0` when `x` is eligible as a runtime index (`isNativeOpaqueValueId`, or `isNativeClassDictionaryId` under scoped-dictionary mode).
- Local `let`-bound variables in `Γ` are eligible as `TermVarTy` indices only when they have unrestricted multiplicity `Many` (`not (b ∈ let_vars) || idMult b == Many`). This prevents duplicating a linear `let`-bound thunk through type-level references.
- An erased `TyVar` `a : κ` or `CoVar` `c : τ_1 ~_ρ τ_2` is available in types and coercions under `Rel(Γ)`, but cannot appear as a runtime `Var` expression in `Γ ⊢ e : τ`.

### 3.3 Core Runtime Indices (`isNativeOpaqueValueId`) and Structural Domains (`isNativeIndexType`)

Dependent Core distinguishes two predicates in `GHC.Core.Type`:

- **Core binder and term-variable admissibility (`isNativeOpaqueValueId` / `isNativeOpaqueValueType`)**: `GHC.Core.Lint` checks this predicate on `DepFunTy` binders and local `TermVarTy` indices. Any local non-`CoVar`, non-join `Id` with a well-kinded multiplicity whose type has kind `Type` (`tcIsLiftedTypeKind (typeKind τ)`) is admissible in Core — including algebraic datatypes, newtypes, type variables, and function types. Unlifted types (`TYPE r` with `r ≠ LiftedRep`) are rejected as `DepFunTy` domains.
- **Structural index domains (`isNativeIndexType`)**: The typechecker and source-equation certifier use `isNativeIndexType` to classify domains that support dependent pattern refinement, promoted constructor indices, and `SourceTable` certification:
  - Lifted algebraic datatypes and GADT index domains (including nullary enums and recursive structural types such as `Nat`, `Bool`, `Ordering`, `Fin n`).
  - Closed parameterized containers (`[a]`, `Maybe a`, `Either a b`, `(a, b)`, `Vec a n`), where recursive occurrences of the datatype use regular type arguments.
  - Function domains (`a -> b` and `DepFunTy` callbacks) for higher-order retained parameters (`isNativeIndexFunctionId` and `isNativeDepFunctionId`).
  - Runtime `Type` witnesses (`foreach (a :: Type) ->`), backed by `Typeable` evidence.
  - Explicit primitive field types inside algebraic containers (`Int#`, `Word#`, `Char#`, `Float#`, `Double#`, `ByteArray#`, unboxed tuples `(# a, b #)`).
  - Acyclic lifted newtypes (`isNativeNewtypeDomain`) work as `foreach` domains, retained constructor fields, dependent-record witnesses, and fields of structural datatypes (`isNativeIndexType` unwraps non-root acyclic lifted newtype fields while keeping `isNativeClosedIndexType` non-newtype). Unbanged newtype patterns stay lazy and non-refining; matching an inner algebraic constructor or an explicit bang (`!(MkN x)`, `MkN !x`, or `-XStrict`) emits a strict `Case` on the forward newtype unwrap cast (`peelNewtypeUnwrapCast`) with a nominal proof whose promoted newtype wrappers are reconstructed by `wrapPromotedNewtypes`. Bare unboxed types remain rejected as `foreach` domains.
  - For imported declarations, `NativeDomainShape` (`GHC.Core.TyCon`) runs a lazy precheck during interface loading to reject alias-only type-synonym cycles and validate domain shapes before allocating local `Id`s.

### 3.4 Retained Constructor Telescopes (`DataCon`)

An algebraic GADT constructor can interleave universal `forall` binders, existential `forall` binders, class and equality constraints, and visible or invisible `foreach` fields:

```text
MkT :: forall a -> foreach (n :: Nat) -> Vec a n -> T
```

`GHC.Core.DataCon` uses these fields to represent a constructor telescope. A source GADT can also give its worker leading existential `CoVar`s (see below):

- `dcUnivTyVars`: datatype parameters in datatype declaration order.
- `dcExTyCoVars`: existential type and coercion variables bound before source fields. Leading `dcExTyCoVars` and prefix `dcOtherTheta` constraints can coexist with late `dcTeleBndrs` on the same constructor.
- `dcOrigArgBinders :: [Maybe Id]` (expanded to worker slots by `dataConRepFieldBinders`): optional retained field binders aligned with `dcOrigArgTys`. Retained runtime `Id`s live here rather than in `dcExTyCoVars`.
- `dcTeleBndrs :: [ConTeleBndr]`: worker binders interleaved after source fields at non-decreasing `ctb_after` positions (`Note [Constructor telescope after the fields]` in `GHC.Core.DataCon`). Each `ConTeleBndr { ctb_after, ctb_var, ctb_vis }` binds a nominal equality `CoVar`, a post-field class dictionary `Id` (`Inferred`), or a late type variable `TyVar` (`Specified` or `Required`). Its type or kind can mention prefix type variables, retained fields before `ctb_after`, and earlier telescope type variables.
- Worker kind evidence: when an earlier `EqSpec` relates the kinds of later index `EqSpec`s, the worker binds the initial homogeneous proofs as existential `CoVar`s in `dcExTyCoVars`. A later kind that mentions a refined index extends this prefix through the proof for that index. The wrapper supplies reflexive proofs in source order (`Note [Kind evidence in GADT workers]` in `GHC.Core.DataCon`; `dataConGadtSourceCoercions_maybe` recovers the source coercions).
- `dcEqSpec :: [EqSpec]`: trailing equality constraints derived from the constructor's return type (for example, `Cmp m (plus m (S z))` elaborates to a fresh universal parameter `r` and `r ~# plus m (S z)`). By `Note [The dcEqSpec domain invariant]`, the left-hand variables of `dcEqSpec` belong to `dcUnivTyVars` and never occur in `dcExTyCoVars` or `dcOtherTheta`.

A result equality can mention a late erased type binder. For example,
`Pack :: foreach (n :: Nat) -> forall a. Vec a n -> Sized a` gives the
worker a fresh universal parameter `r`. The worker binds `a` after
`n` and takes `r ~# a` after the fields.

The boxed equality class `(a :: k) ~~ (b :: l)` is the built-in case. Its worker is `HEq# :: forall k l (a :: k) (b :: l). forall (ck :: k ~# l). (a |> ck) ~# b => a ~~ b`. Both coercion variables are homogeneous, and the index field depends on the existential `ck`. A superclass selector cannot bind `ck` in its result, so `(~~)` has no ordinary superclass selector (`Note [The HEq# evidence telescope]` in `GHC.Builtin.WiredIn.Types`).

A late type variable (or a monotype mentioning a late type variable, such as
`AtM :: foreach (n :: Nat) -> forall (i :: Fin n) -> AtM n (Just i)`) can also
refine an index with a different kind. For
`At :: foreach (n :: Nat) -> forall (i :: Fin n) -> At n i`,
the worker takes `c :: m ~# n` followed by
`d :: (j |> Fin c) ~# i`. For a non-variable right-hand side such as `Just i`,
the worker casts the right-hand side by the inverse lifted kind coercion,
`d :: m' ~# (Just i |> sym (Maybe (Fin c)))`. Both equalities are homogeneous. The
`dcRetainedResultProofs` suffix places both proofs after `n` and
`i`. The first proof needs a named binder because the second proof
refers to it. The interface reader regenerates the binders from
the source EqSpecs. The promoted constructor keeps its source binders
and source result.

Each retained field enters scope over subsequent field types, later `dcTeleBndrs`, and `dcEqSpec` equations in source order. A retained field that determines another type stays boxed in one worker slot so its `Id` preserves `DepFunTy` scope. A strict independent retained field in a positional constructor without result equalities or a post-field telescope can unpack. The source telescope keeps the binder, and the boxer can rebuild its value inside a pattern match. The worker uses `dcr_field_counts` and `dataConRepTeleBndrs` to remap `ctb_after` from source fields to worker slots. See `Note [Unpacked ordinary fields in retained constructors]`. When the user quantifier order differs from datatype parameter order, GHC generates a wrapper that reorders arguments while the worker quantifies in datatype order. Eligible retained constructors with telescopes also promote into type constructors via `promotedRetainedConTelescope` (`dataConHasPromotedRetainedTele` in `GHC.Core.DataCon`), lifting retained fields and post-field equality constraints into promoted `TyCon` binders and closed-family branch coercion binders (`cab_cvs`).

## 4. Kinding and Type Well-Formedness (`Γ ⊢ τ : κ`)

All kinding rules operate in `Rel(Γ)` (written `Γ` below when unambiguous).

### 4.1 Variables and Runtime Indices

```text
   (a : κ) ∈ Γ
  -------------- (K-TyVar)
   Γ ⊢ a : κ

   (b :_π τ) ∈ Γ    eligible_index(Γ, b)    τ_b = varType(b)    π_b = idMult(b)
  ------------------------------------------------------------------------------- (K-TermVar)
                           Γ ⊢ TermVarTy b : τ_b
```

Side condition `eligible_index(Γ, b)`:

- Either `b` is a named opaque top-level function or value identifier (`isNativeNamedOpaqueFunctionId` or `isNativeNamedOpaqueValueId`),
- Or `b` is a local variable in scope with matching `varType` and `idMult` such that `isNativeOpaqueValueId b` holds and (`b ∉ let_vars(Γ)` or `π = Many`),
- Or scoped-dictionary mode is enabled and `isNativeClassDictionaryId b` holds.

```text
   (f :_π (τ_dom ->_{μ,π'} τ_res)) ∈ Γ    isNativeIndexFunctionId(f)
   Γ ⊢ τ : τ_dom
  -------------------------------------------------------------------- (K-TermApp-Fun)
                     Γ ⊢ TermAppTy f τ : τ_res

   (f :_π (Π_{DepFunVisible} (b :_{π'} τ_dom). τ_res)) ∈ Γ    isNativeDepFunctionId(f)
   Γ ⊢ τ : τ_dom
  -------------------------------------------------------------------------------------- (K-TermApp-Dep)
                      Γ ⊢ TermAppTy f τ : τ_res[b := τ]
```

Curried runtime calls `AppTy (TermAppTy f τ_1) τ_2` are permitted only when the spine forms a valid native call (`nativeCallSpine_maybe` succeeds).

```text
   scoped_dict_mode    checkScopedSelectorHead(Γ, sel, insts, d) = Just (_, dict_expr, τ_dom, κ_res)
   ∀i. Γ ⊢ inst_i : _    Γ ⊢ dict_expr : _    Γ ⊢ τ : τ_dom    Γ ⊢ κ : Type    κ = κ_res
  ---------------------------------------------------------------------------------------------------- (K-ClassApp)
                          Γ ⊢ ClassAppTy sel insts (TermVarTy d) τ κ : κ
```

`ClassAppTy` requires the dictionary operand to be a scoped `TermVarTy d` variable in scope (`isNativeClassDictionaryId`), while the value operand `τ` can be any well-kinded type of kind `τ_dom` (including variables, promoted constructors, and nested index expressions). The standalone variable-operand helper `checkScopedSelectorShape` remains for cases where the operand must be a `TermVarTy`.

### 4.2 Constructors, Application, Arrows, and Quantifiers

```text
   tyConKind(T) = κ_0    Γ ⊢_app κ_0 @ [τ_1, ..., τ_n] ~> κ
   (T is not a saturated FunTy; synonyms/families satisfy arity or partial-function rules)
  ----------------------------------------------------------------------------------------- (K-TyConApp)
                                Γ ⊢ T τ_1 ... τ_n : κ

   Γ ⊢ τ_1 : κ_1    Γ ⊢_app κ_1 @ [τ_2] ~> κ
   τ_1 ≠ TyConApp _ _    τ_1 ≠ TermVarTy f (for native function f)
  ------------------------------------------------------------------ (K-App)
                          Γ ⊢ τ_1 τ_2 : κ
```

Here `Γ ⊢_app κ_fun @ [τ_1, ..., τ_n] ~> κ_res` instantiates `ForAllTy` and `FunTy` kind binders left-to-right via `lintApp` (Section 7). `DepFunTy` binders cannot appear inside a type-level application spine.

```text
   Γ ⊢ τ_1 : TYPE r_1 (or CONSTRAINT r_1 per af)
   Γ ⊢ τ_2 : TYPE r_2 (or CONSTRAINT r_2 per af)
   Γ ⊢ μ : Matchability    Γ ⊢ π : Multiplicity    lintArrow(af, μ, τ_1, τ_2, π)
   κ_res = Type  (if af ∈ {FTF_T_T, FTF_C_T})  |  Constraint  (if af ∈ {FTF_T_C, FTF_C_C})
  ----------------------------------------------------------------------------------------- (K-Fun)
                              Γ ⊢ FunTy af μ π τ_1 τ_2 : κ_res

   Γ ⊢ μ : Matchability    Γ ⊢ κ : TYPE r (or CONSTRAINT r)    Γ, a : κ ⊢ τ : κ_body
   (if a is a CoVar: vf is a Core TyLam flag, and μ = U implies a ∈ fv(τ))
   (no skolem escape of a in κ_body)
  ------------------------------------------------------------------------------------ (K-ForAll)
                     Γ ⊢ ForAllTy μ (a :_{vf} κ) τ : κ_body
```

Matchability defaults (`GHC.Matchability`, Proposal #242):

- Ordinary value arrows default to `U` (`Unmatchable`).
- Datatype and class constructor kind arrows default to `M` (`Matchable`).
- Type synonym and type family arity prefixes use `U` while preserving the declared result kind.
- Runtime type and coercion lambdas require `U`; generative datatype and class quantifiers use `M`.

### 4.3 Dependent Functions, Scoped Dictionaries, and Existentials

```text
   isNativeOpaqueValueId(b)    (vd = DepFunInvisible  ∨  b ∈ fv(τ_2))
   Γ ⊢ τ_1 : Type    Γ ⊢ π : Multiplicity    Γ, b :_π τ_1 ⊢ τ_2 : Type
  ----------------------------------------------------------------------- (K-DepFun)
                   Γ ⊢ DepFunTy vd (b :_π τ_1) τ_2 : Type

   scoped_dict_mode    isNativeClassDictionaryId(d)
   Γ ⊢ τ_1 : Constraint    Γ, d :_dict τ_1 ⊢ τ_2 : Type
  ------------------------------------------------------- (K-DepDict)
               Γ ⊢ DepDictTy (d : τ_1) τ_2 : Type

   isTyVar(a)    Γ ⊢ κ : Type    Γ, a : κ ⊢ τ : Type
  ----------------------------------------------------- (K-Exists)
             Γ ⊢ ExistsTy ef (a : κ) τ : Type
```

Canonicalization invariant for `mkDepFunTy` / `mkDepFunTyWithVis`:

- Every visible `DepFunVisible` binder with `b ∉ fv(τ_2)` canonicalizes to an unmatchable ordinary visible arrow `FunTy FTF_T_T U (idMult b) τ_1 τ_2`, regardless of multiplicity (including `%1`). `GHC.Core.Lint` rejects any vacuous visible `DepFunTy`.
- Only invisible `DepFunInvisible` binders preserve vacuous `DepFunTy`, so visibility coercions retain binder structure (an invisible `FunTy` represents a predicate argument and cannot represent a retained value binder).

### 4.4 Literals, Kind Casts, and Coercion Types

```text
   lit has built-in kind κ_lit
   (Nat, Symbol, Char, Int#, Word#, ByteArray#, Float#, or Double#)
  ------------------------------------------------------------------- (K-Lit)
                            Γ ⊢ lit : κ_lit
```

`TyLit` in `GHC.Core.TyCo.Rep` comprises `NumTyLit` (`Nat`), `StrTyLit` (`Symbol`), `CharTyLit` (`Char`), `IntPrimTyLit` (`Int#`), `WordPrimTyLit` (`Word#`), `BigNatPrimTyLit` (`ByteArray#` / `BigNat#`, backing promoted `Integer` and `Natural` payloads), `FloatPrimTyLit` (`Float#`, IEEE-754 binary32 `Word32` bit pattern), and `DoublePrimTyLit` (`Double#`, IEEE-754 binary64 `Word64` bit pattern).

```text
   Γ ⊢ τ : κ_1    Γ ⊢ γ : κ_1 ~_N κ_2    Γ ⊢ κ_2 : Type
  ------------------------------------------------------- (K-Cast)
                      Γ ⊢ τ |> γ : κ_2

   Γ ⊢ γ : τ_1 ~_ρ τ_2    Γ ⊢ τ_1 : κ    Γ ⊢ τ_2 : κ
  ----------------------------------------------------- (K-Coercion)
            Γ ⊢ CoercionTy γ : (τ_1 ~_ρ# τ_2)
```

## 5. Homogeneous Coercion Typing (`Γ ⊢ γ : τ₁ ~_ρ τ₂`)

### 5.1 Homogeneous Primitive Equality Types (`#17368`)

Dependent Core uses homogeneous primitive equality type constructors (`GHC.Builtin.WiredIn.Prim`):

```text
(~#)  :: forall k. k -> k -> CONSTRAINT ZeroBitRep    -- Nominal          (roles: [N, N, N])
(~R#) :: forall k. k -> k -> CONSTRAINT ZeroBitRep    -- Representational (roles: [N, R, R])
(~P#) :: forall k. k -> k -> CONSTRAINT ZeroBitRep    -- Phantom          (roles: [N, P, P])
```

Key invariants:

- Every `CoVar` in Core binds a homogeneous equality `τ_1 ~_ρ# τ_2` where `typeKind τ_1 = typeKind τ_2 = κ`.
- Every `Coercion` expression in Core (`Expr.Coercion γ`) has equal endpoint kinds (`typeKind τ_1 = typeKind τ_2`).
- Internal coercion AST constructors (`GRefl`, `KindCo`, `ForAllCo`, `CoercionHole`) can still carry heterogeneous intermediate coercions during coercion construction and typechecking. Whenever a coercion is abstracted as a `CoVar` or placed in a Core `Coercion` expression, heterogeneous endpoints are split into a kind coercion `γ_κ : κ_1 ~_N κ_2` paired with a homogeneous cast coercion `(τ_1 |> γ_κ) ~_ρ τ_2`.
- `SelTyCon` indices on `(~#)`, `(~R#)`, and `(~P#)` are `0` (shared kind `k`), `1` (left endpoint), and `2` (right endpoint).

We write `Γ ⊢ γ : τ_1 ~_ρ τ_2` for the general coercion judgment (allowing heterogeneous intermediate endpoints `τ_1 : κ_1` and `τ_2 : κ_2` related by `KindCo γ : κ_1 ~_N κ_2`), and `Γ ⊢_hom γ : τ_1 ~_ρ τ_2` when `κ_1 = κ_2`.

### 5.2 Core Coercion Formation Rules

#### Reflexivity, Variables, Symmetry, Transitivity, Subtyping, and Kind Extraction

```text
   Γ ⊢ τ : κ
  ----------------------- (C-Refl)
   Γ ⊢ Refl τ : τ ~_N τ

   Γ ⊢ τ : κ_1    Γ ⊢ γ_κ : κ_1 ~_N κ_2
  ------------------------------------------------------- (C-GRefl)
   Γ ⊢ GRefl ρ τ (MCo γ_κ) : τ ~_ρ (τ |> γ_κ)

   (c : τ_1 ~_ρ# τ_2) ∈ Γ
  ------------------------- (C-CoVar)
   Γ ⊢ CoVarCo c : τ_1 ~_ρ τ_2

   Γ ⊢ γ : τ_1 ~_ρ τ_2
  ----------------------------- (C-Sym)
   Γ ⊢ SymCo γ : τ_2 ~_ρ τ_1

   Γ ⊢ γ_1 : τ_1 ~_ρ τ_2    Γ ⊢ γ_2 : τ_2 ~_ρ τ_3
  ------------------------------------------------- (C-Trans)
          Γ ⊢ TransCo γ_1 γ_2 : τ_1 ~_ρ τ_3

   Γ ⊢ γ : τ_1 ~_N τ_2
  ---------------------------- (C-Sub)
   Γ ⊢ SubCo γ : τ_1 ~_R τ_2

   Γ ⊢ γ : τ_1 ~_ρ τ_2    Γ ⊢ τ_1 : κ_1    Γ ⊢ τ_2 : κ_2
  --------------------------------------------------------- (C-Kind)
                 Γ ⊢ KindCo γ : κ_1 ~_N κ_2
```

When `mγ = MRefl`, `GRefl ρ τ MRefl` has type `τ ~_ρ τ`.

#### Structural Congruence Rules

```text
   ∀i. Γ ⊢ γ_i : τ_i ~_{ρ_i} σ_i    ρ_i = tyConRole(ρ, T, i)
   Γ ⊢ T τ_1 ... τ_n : κ_1    Γ ⊢ T σ_1 ... σ_n : κ_2
   (T is not a saturated FunTy or saturated TypeSynonym)
  ----------------------------------------------------------------- (C-TyConApp)
   Γ ⊢ TyConAppCo ρ T [γ_1, ..., γ_n] : (T τ_1 ... τ_n) ~_ρ (T σ_1 ... σ_n)

   Γ ⊢ γ_1 : τ_1 ~_ρ σ_1    Γ ⊢ γ_2 : τ_2 ~_{ρ_2} σ_2
   (ρ = P ⇒ ρ_2 ∈ {N, P};   ρ ∈ {N, R} ⇒ ρ_2 = N)
   Γ ⊢ τ_1 τ_2 : κ_1    Γ ⊢ σ_1 σ_2 : κ_2    γ_1 ≠ TyConAppCo _ _ _
  -------------------------------------------------------------------- (C-App)
             Γ ⊢ AppCo γ_1 γ_2 : (τ_1 τ_2) ~_ρ (σ_1 σ_2)

   (f :_π (τ_dom -> τ_res)) ∈ Γ    isNativeIndexFunctionId(f)
   Γ ⊢ γ : τ_1 ~_N τ_2    Γ ⊢ τ_1 : τ_dom    Γ ⊢ τ_2 : τ_dom
  -------------------------------------------------------------- (C-TermApp)
       Γ ⊢ TermAppCo f γ : (TermAppTy f τ_1) ~_N (TermAppTy f τ_2)

   Γ ⊢ γ_1 : τ_1 ~_ρ σ_1    Γ ⊢ γ_2 : τ_2 ~_ρ σ_2
   Γ ⊢ γ_μ : μ_1 ~_{ρ_m} μ_2    Γ ⊢ γ_π : π_1 ~_{ρ_m} π_2
   (ρ_m = P if ρ = P, else N)
   Γ ⊢ FunTy af_1 μ_1 π_1 τ_1 τ_2 : κ_1    Γ ⊢ FunTy af_2 μ_2 π_2 σ_1 σ_2 : κ_2
  ------------------------------------------------------------------------------- (C-Fun)
   Γ ⊢ FunCo ρ af_1 af_2 γ_μ γ_π γ_1 γ_2
       : (FunTy af_1 μ_1 π_1 τ_1 τ_2) ~_ρ (FunTy af_2 μ_2 π_2 σ_1 σ_2)
```

#### Quantifier and Dependent-Function Congruence

```text
   Γ ⊢ γ_μ : μ_1 ~_N μ_2    Γ ⊢ μ_1 : Matchability    Γ ⊢ μ_2 : Matchability
   (mγ_κ = MRefl ⇒ κ_1 = κ_2 = varType(a);
    mγ_κ = MCo γ_κ ⇒ Γ ⊢ γ_κ : κ_1 ~_N κ_2 ∧ κ_1 = varType(a))
   Γ, a : κ_1 ⊢ γ_body : τ_1 ~_ρ τ_2
   (ρ = N ⇒ eqForAllVis(vf_1, vf_2))
   (if a is a CoVar: vf_1, vf_2 are Core TyLam flags and a occurs only in Refl/GRefl of γ_body)
  ----------------------------------------------------------------------------------------------- (C-ForAll)
   Γ ⊢ ForAllCo vf_1 vf_2 γ_μ (a : mγ_κ) γ_body
       : (ForAllTy μ_1 (a :_{vf_1} κ_1) τ_1) ~_ρ (ForAllTy μ_2 (a :_{vf_2} κ_2) τ_2[a := a |> SymCo mγ_κ])

   isNativeOpaqueValueId(b)    τ_dom1 = varType(b)
   (mγ_dom = MRefl ⇒ τ_dom2 = τ_dom1;
    mγ_dom = MCo δ ⇒ Γ ⊢ δ : τ_dom1 ~_N τ_dom2 ∧ isNativeIndexDomainConversion(τ_dom1, τ_dom2))
   Γ, b :_π τ_dom1 ⊢ γ_body : τ_1 ~_ρ τ_2    Γ, b :_π τ_dom1 ⊢ τ_1 : Type    Γ, b :_π τ_dom1 ⊢ τ_2 : Type
   (ρ = N ⇒ eqDepFunVis(vd_1, vd_2))
  ----------------------------------------------------------------------------------------------------------- (C-DepFun)
   Γ ⊢ DepFunCo vd_1 vd_2 b mγ_dom γ_body
       : (DepFunTy vd_1 (b :_π τ_dom1) τ_1) ~_ρ (DepFunTy vd_2 (b' :_π τ_dom2) τ_2[b := b' |> SymCo mγ_dom])
```

The Haskell type is `DepFunTyFlag`. As a pattern, `DepFunInvisible` matches both `DepFunInvisibleSpec` forms. As an expression, `DepFunInvisible` builds `DepFunInvisibleSpec SpecifiedSpec`. The pattern and expression `DepFunInferred` is `DepFunInvisibleSpec InferredSpec`. `eqDepFunVis` equates the two invisible forms, so the rules below treat them as one `DepFunInvisible`. The interface type `trRetVis` keeps the three values `Required`, `Specified`, and `Inferred`.

A representational `DepFunCo` with `vd_1 ≠ vd_2` converts between `DepFunVisible` (`foreach ->`) and `DepFunInvisible` (`foreach .`) without allocating a wrapper lambda at runtime.

#### Decomposition and Instantiation Rules

```text
   Γ ⊢ γ : (T τ_1 ... τ_n) ~_ρ (T σ_1 ... σ_n)
   isInjectiveTyCon(T, ρ)    0 ≤ i < n    ρ_i = tyConRole(ρ, T, i)
  ------------------------------------------------------------------- (C-Sel-TyCon)
                 Γ ⊢ SelCo (SelTyCon i ρ_i) γ : τ_i ~_{ρ_i} σ_i

   Γ ⊢ γ : (FunTy af_1 μ_1 π_1 τ_1 τ_2) ~_ρ (FunTy af_2 μ_2 π_2 σ_1 σ_2)
  ------------------------------------------------------------------------ (C-Sel-Fun)
   Γ ⊢ SelCo (SelFun SelMatch) γ : μ_1 ~_{ρ_m} μ_2
   Γ ⊢ SelCo (SelFun SelMult)  γ : π_1 ~_{ρ_m} π_2
   Γ ⊢ SelCo (SelFun SelArg)   γ : τ_1 ~_ρ σ_1
   Γ ⊢ SelCo (SelFun SelRes)   γ : τ_2 ~_ρ σ_2

   Γ ⊢ γ : (ForAllTy μ_1 (a : κ_1) τ_1) ~_ρ (ForAllTy μ_2 (b : κ_2) τ_2)
   ρ ≠ P    (both binders are TyVars or both are CoVars)
  ------------------------------------------------------------------------ (C-Sel-ForAll)
   Γ ⊢ SelCo (SelForAll SelFAMatch) γ : μ_1 ~_N μ_2
   Γ ⊢ SelCo (SelForAll SelKind)    γ : κ_1 ~_N κ_2

   Γ ⊢ γ : (f τ) ~_N (g σ)
   isMatchableFunTy(typeKind(f))    isMatchableFunTy(typeKind(g))
  ------------------------------------------------------------------ (C-LR)
   Γ ⊢ LRCo CLeft  γ : f ~_N g
   Γ ⊢ LRCo CRight γ : τ ~_N σ

   Γ ⊢ γ : (ForAllTy μ_1 (a : κ_1) τ_1) ~_ρ (ForAllTy μ_2 (b : κ_2) τ_2)
   Γ ⊢ γ_arg : σ_1 ~_N σ_2    Γ ⊢ σ_1 : κ_1    Γ ⊢ σ_2 : κ_2
  ------------------------------------------------------------------------ (C-Inst)
             Γ ⊢ InstCo γ γ_arg : τ_1[a := σ_1] ~_ρ τ_2[b := σ_2]
```

Decomposition via `LRCo` requires matchability `M` on both function kinds (`isMatchableFunTy`). Forward congruence (`AppCo`) applies to both `M` and `U`.

#### Axiom and Universal Coercions

```text
   ∀i. Γ ⊢ γ_i : τ_i ~_{ρ_i} σ_i    [ρ_1, ..., ρ_n] = coAxiomRuleArgRoles(ax)
   ax proves (τ_L, τ_R) from [(τ_1, σ_1), ..., (τ_n, σ_n)] at role ρ
   (checked per form of ax: see below)
  ----------------------------------------------------------------------------- (C-Axiom)
                   Γ ⊢ AxiomCo ax [γ_1, ..., γ_n] : τ_L ~_ρ τ_R

   Γ ⊢ τ_1 : κ_1    Γ ⊢ τ_2 : κ_2    ∀j. Γ ⊢ γ_dep,j : _ ~_N _
   prov admits role ρ  (PhantomProv: P; CanonicalProv: R; ProofIrrelProv: N/R; PluginProv, SubMultProv, ZappedProv: unchecked)
  --------------------------------------------------------------------------------------------- (C-Univ)
                      Γ ⊢ UnivCo prov ρ [γ_dep...] τ_1 τ_2 : τ_1 ~_ρ τ_2
```

The premise "`ax` proves" depends on the form of the `CoAxiomRule`. `lintCoercion` checks each argument role exactly against `coAxiomRuleArgRoles`. It then checks the premise as follows:

- `BuiltInFamRew`: `bifrw_proves` returns `Just` for the argument types.
- `BuiltInFamInj`: exactly one argument, and `bifinj_proves` returns `Just`.
- `BuiltInRule`: the `proves` function returns `Just`. The `FromNaturalNum` rule instead uses `validFromNaturalNumStepWithPlatform` with the target platform.
- `UnbranchedAxiom` and `BranchedAxiom`: the branch index is in range, and `lintBranch` checks the branch against the argument types.

`lintCoercion` for `UnivCo` enforces the role only for `PhantomProv` and `CanonicalProv`. The provenances are `PhantomProv`, `ProofIrrelProv`, `PluginProv`, `SubMultProv`, `ZappedProv`, and `CanonicalProv`. `ProofIrrelProv` relates two `Coercion` types of equal kind. Its role is nominal or representational, and Lint checks this only for type-evaluation plugin evidence. `SubMultProv`, `CanonicalProv`, and `ZappedProv` are compiler-only provenances. Type-evaluation plugin evidence can contain them only when they match compiler evidence in scope (`matchesCompilerUnivCo`).

### 5.3 Built-In Coercion Rules (`GHC.Builtin.CoercionRules`)

Interface-serializable built-in `CoAxiomRule`s extend `AxiomCo` for dependent constructs:

| Rule name | Role | Purpose |
| :--- | :--- | :--- |
| `NominalExistsCo` / `RepresentationalExistsCo` (explicit & implicit) | `N` / `R` | Lifts a `ForAllCo` between `ForAllTy U a τ_1` and `ForAllTy U a τ_2` to equality between `ExistsTy ef a τ_1` and `ExistsTy ef a τ_2`. |
| `MatchableAppProjection` (`CLeft` / `CRight`) | `N` | Projects the head or argument from a nominal equality between matchable applications when saved head/argument evidence witnesses the split. |
| `ClassAppMethod` | `N` | Reduces a ground `ClassAppTy sel insts (TermVarTy d) op κ` to the certified `SourceTable` family application of the resolved class instance method. |
| `ClassAppSuper` | `N` | Equates two `ClassAppTy` indices whose dictionary variables stand in a direct superclass-to-subclass relation for the same class instance and operand. |
| `ClassAppCong` | `N` | Proves nominal operand congruence `ClassAppTy sel insts (TermVarTy d) op_1 κ ~_N ClassAppTy sel insts (TermVarTy d) op_2 κ` from `op_1 ~_N op_2` (`GHC.Core.Coercion.classAppCongRule` / `mkClassAppCongCo`). |
| `ScopedSigmaClosure` / `ScopedLambdaClosure` | `N` | Proves nominal equality between defunctionalized higher-order closure representations capturing scoped variables. |
| `ScopedLambdaEta` | `N` | Proves nominal equality for certified eta-equivalent scoped closure representations. |
| `ScopedCaseTree` | `N` | Proves nominal equality between equivalent certified case-tree representations. |
| `FromNaturalNum` | `N` | Proves one platform-exact nominal reduction step of `FromNatural` on built-in numeric types (`Int`, `Word`, `Integer`) and certified Peano natural types (`proveFromNaturalNum` and `validFromNaturalNumStepWithPlatform`, checked by `GHC.Core.Lint`). |
| `BoxedPairReconstruction` | `N` | Reconstructs a promoted boxed pair `'((fst p), (snd p)) ~# p` for certified boxed-pair projections. |
| `typeNatCoAxiomRules` | `N` | Built-in arithmetic identities over `GHC.TypeNats`. |

### 5.4 Scoped Family Normalization Beneath `DepFunTy`

The constraint solver and `tcRewriteFamilyAxioms` reduce top-level closed and open type-family axioms beneath `DepFunTy` binders at Nominal and Representational roles (`mkDepFunRedn`), leaving stuck applications neutral:

- Normalization beneath a `DepFunTy` binder excludes ambient local Given equalities and solver plugins so rewriting never captures an out-of-scope coercion variable.
- Normalization never performs general function eta-expansion (preserving `seq (\x -> bottom) True` versus `seq bottom True`).
- After rewriting both endpoints, the canonicalizer checks alpha-equivalence of `DepFunTy`, `ExistsTy`, `TermVarTy`, `TermAppTy`, and `ClassAppTy` by reflexivity.

## 6. Expression Typing and Graded Usage (`Γ ⊢ e : τ | Δ`)

Expression typing tracks a usage environment `Δ` (`UsageEnv`) mapping each runtime variable in scope to its runtime usage multiplicity (`0`, `1`, `Many`, or a multiplicity expression). Following GraD:

- Type and coercion occurrences (`Type τ`, `Coercion γ`, `TermVarTy b`, `TermAppTy f arg`, `ClassAppTy`, and cast coercions) contribute `0` usage (`zeroUE`).
- Term-level occurrences consume `1` unit of the variable's usage, scaled by the binder's declared multiplicity `π` at application and `case` sites.
- Sub-usage checking (`Δ(x) ⊆ π`) ensures that a `%1` binder is used linearly at runtime even when it appears zero or many times inside dependent types and coercions.

### 6.1 Variables, Literals, Coercions, and Casts

```text
   (x :_π τ) ∈ Γ    isNonCoVarId(x)    (not a type-data constructor)
  --------------------------------------------------------------------- (T-Var)
                       Γ ⊢ x : τ | { x ↦ 1 }

   lit has type τ_lit
  -------------------------------- (T-Lit)
   Γ ⊢ Lit lit : τ_lit | ∅

   Γ ⊢_hom γ : τ_1 ~_ρ τ_2
  ---------------------------------------------- (T-Coercion)
   Γ ⊢ Coercion γ : (τ_1 ~_ρ# τ_2) | ∅

   Γ ⊢ e : τ_1 | Δ    Γ ⊢ γ : τ_1 ~_R τ_2    Rel(Γ) ⊢ τ_2 : TYPE r
  ------------------------------------------------------------------- (T-Cast)
                       Γ ⊢ e |> γ : τ_2 | Δ
```

### 6.2 Abstractions (`Lam`)

```text
   Rel(Γ) ⊢ κ : TYPE r (or CONSTRAINT r)    Γ, a : κ ⊢ e : τ | Δ
  ----------------------------------------------------------------- (T-Lam-Ty)
   Γ ⊢ λ(a : κ). e : ForAllTy U (a :_{Inferred} κ) τ | Δ

   Rel(Γ) ⊢ τ_1 : κ    Rel(Γ) ⊢ τ_2 : κ    Γ, c : τ_1 ~_ρ# τ_2 ⊢ e : τ | Δ
  --------------------------------------------------------------------------- (T-Lam-Co)
   Γ ⊢ λ(c : τ_1 ~_ρ# τ_2). e : ForAllTy U (c :_{Inferred} (τ_1 ~_ρ# τ_2)) τ | Δ

   Rel(Γ) ⊢ τ_1 : TYPE r    Γ, x :_π τ_1 ⊢ e : τ_2 | Δ    x ∉ fv(τ_2)    Δ(x) ⊆ π
  ----------------------------------------------------------------------------------- (T-Lam-Val)
                Γ ⊢ λ(x :_π τ_1). e : FunTy FTF_T_T U π τ_1 τ_2 | Δ \ x

   isNativeOpaqueValueId(b)    Rel(Γ) ⊢ τ_1 : Type
   Γ, b :_π τ_1 ⊢ e : τ_2 | Δ    b ∈ fv(τ_2)    Rel(Γ), b :_π τ_1 ⊢ τ_2 : Type    Δ(b) ⊆ π
  ------------------------------------------------------------------------------------------- (T-Lam-DepFun)
             Γ ⊢ λ(b :_π τ_1). e : DepFunTy DepFunVisible (b :_π τ_1) τ_2 | Δ \ b

   scoped_dict_mode    isNativeClassDictionaryId(d)    Rel(Γ) ⊢ τ_1 : Constraint
   Γ, d :_dict τ_1 ⊢ e : τ_2 | Δ    d ∈ fv(τ_2)    Rel(Γ), d :_dict τ_1 ⊢ τ_2 : Type
  ------------------------------------------------------------------------------------- (T-Lam-DepDict)
                 Γ ⊢ λ(d : τ_1). e : DepDictTy (d : τ_1) τ_2 | Δ \ d
```

Value lambdas whose binder occurs free in the result type produce a visible `DepFunTy` (or `DepDictTy` for scoped dictionaries). An invisible `DepFunInvisible` type is introduced by casting a visible `DepFunTy` with a representational visibility `DepFunCo`.

### 6.3 Applications (`App`)

```text
   Γ ⊢ e : ForAllTy μ (a : κ) τ | Δ    Rel(Γ) ⊢ σ : κ    σ ≠ CoercionTy _
  -------------------------------------------------------------------------- (T-App-Ty)
                        Γ ⊢ e (Type σ) : τ[a := σ] | Δ

   Γ ⊢ e : ForAllTy μ (c : τ_1 ~_ρ# τ_2) τ | Δ    Γ ⊢_hom γ : τ_1 ~_ρ τ_2
  -------------------------------------------------------------------------- (T-App-Co)
                    Γ ⊢ e (Coercion γ) : τ[c := γ] | Δ

   Γ ⊢ e_1 : FunTy af μ π τ_1 τ_2 | Δ_1    Γ ⊢ e_2 : τ_1 | Δ_2
  --------------------------------------------------------------- (T-App-Val)
                 Γ ⊢ e_1 e_2 : τ_2 | Δ_1 + π · Δ_2

   Γ ⊢ e_1 : DepFunTy vd (b :_π τ_1) τ_2 | Δ_1    Γ ⊢ e_2 : τ_1 | Δ_2
   admissible_retained_arg(Γ, b, τ_2, e_2) = idx
  ----------------------------------------------------------------------- (T-App-DepFun)
             Γ ⊢ e_1 e_2 : τ_2[b := idx] | Δ_1 + π · Δ_2

   scoped_dict_mode    Γ ⊢ e_1 : DepDictTy (d : τ_1) τ_2 | Δ_1
   e_2 = Var d'    isNativeClassDictionaryId(d')    Γ ⊢ d' : τ_1 | Δ_2
  ----------------------------------------------------------------------- (T-App-DepDict)
       Γ ⊢ e_1 (Var d') : τ_2[d := TermVarTy d'] | Δ_1 + Many · Δ_2
```

Retained argument admissibility (`admissible_retained_arg`, enforced by `lintRetainedArgument`):

- If `b ∉ fv(τ_2)` (vacuous retained binder), any well-typed `e_2` is admissible and substitution is a no-op.
- If `b` is a function-valued retained binder (`isNativeIndexFunctionId b`), `e_2` must denote an admissible function index (`nativeIndexFunctionArgIndex e_2 = Just idx` with `typeKind idx = τ_1`), and any certified source-table head must match the binding in scope.
- Otherwise (`isNativeOpaqueValueId b`), `e_2` must yield a canonical index (`retainedArgIndex e_2 = Just idx`), which covers lexical variables (`TermVarTy`), promoted data constructor trees (`TyConApp`), certified `SourceTable` calls, and casts/ticks around them, with every source-table owner matching its in-scope binding.
- Computed retained arguments that do not directly have a canonical index are ANF-bound before application (with a `DEFAULT [cv]` alias coercion when needed).

### 6.4 Let Bindings (`Let`)

```text
   Rel(Γ) ⊢ σ : κ    Γ, a : κ ⊢ e : τ | Δ    a ∉ fv(τ)
  ------------------------------------------------------- (T-Let-Ty)
             Γ ⊢ let a = Type σ in e : τ | Δ

   Γ ⊢ e_1 : τ_1 | Δ_1    Γ, x :_π τ_1 ⊢ e_2 : τ_2 | Δ_2    x ∉ fv(τ_2)
   Δ_2(x) ⊆ π    (if x is a join point, join-point invariants hold)
  ------------------------------------------------------------------------ (T-Let-NonRec)
          Γ ⊢ let x :_π τ_1 = e_1 in e_2 : τ_2 | (Δ_2 \ x) + Δ_2(x) · Δ_1

   Γ' = Γ, x_1 :_Many τ_1, ..., x_n :_Many τ_n
   ∀i. Γ' ⊢ e_i : τ_i | Δ_i    Γ' ⊢ e : τ | Δ_body    ∀i. x_i ∉ fv(τ)
  ---------------------------------------------------------------------- (T-Let-Rec)
   Γ ⊢ letrec { x_i = e_i } in e : τ | (Δ_body + Many · Σ Δ_i) \ {x_i}
```

### 6.5 First-Class Existentials (`Pack` and `Unpack`)

```text
   Rel(Γ) ⊢ τ_pkg : Type    coreFullView(τ_pkg) = ExistsTy ef (a : κ) τ_body
   Rel(Γ) ⊢ σ : κ    Γ ⊢ e : τ_body[a := σ] | Δ
  ---------------------------------------------------------------------------- (T-Pack)
                      Γ ⊢ Pack τ_pkg σ e : τ_pkg | Δ

   Γ ⊢ e_1 : τ_pkg | Δ_1    coreFullView(τ_pkg) = ExistsTy ef (a : κ) τ_body
   isTyVar(b)    varType(b) = κ    isNonCoVarId(x)    not (isJoinId x)
   Rel(Γ) ⊢ π : Multiplicity    where π = idMult(x)
   τ_x = τ_body[a := b]    Γ, b : κ, x :_π τ_x ⊢ e_2 : τ_res | Δ_2
   b ∉ fv(τ_res)    x ∉ fv(τ_res)
  ---------------------------------------------------------------------------- (T-Unpack)
         Γ ⊢ Unpack (b, x :_π τ_x) = e_1 in e_2 : τ_res | Δ_2[x := Δ_1]
```

`ExistsTy` introduces zero runtime heap boxes: `Pack` evaluates to its payload after erasure, and `Unpack` opens the witness `b` as a fresh skolem in scope over `e_2` while keeping call-by-need laziness on `x`.

### 6.6 Dependent Pattern Matching and Case Evidence (`Case`)

In `case e of b :_π τ_scrut :: τ_res { alt_1; ...; alt_m }`, the result type `τ_res` is checked outside the scope of `b` and outside all alternative binders.

#### Standard Algebraic Alternative

```text
   Γ ⊢ e : T σ_1 ... σ_r | Δ_s    Rel(Γ) ⊢ τ_res : Type
   K has instantiated payload telescope [b_1, ..., b_k] matching T σ_1 ... σ_r
   (interleaving dcTeleBndrs and dcEqSpec when dataConHasLateEvidence K)
   Γ, b :_π (T σ_1 ... σ_r), b_1, ..., b_k ⊢ rhs : τ_res | Δ_alt
   case linearity holds for b and each value binder b_i
  ------------------------------------------------------------------------------ (T-Case-Alt)
        DataAlt K [b_1, ..., b_k] -> rhs  is well-typed at τ_res
```

`lintCoreAlt` selects the alternative form from the shape of the alternative. A `DEFAULT` alternative with one `CoVar` is the alias form (`isNativeIndexAliasAlt`). A `DataAlt` is checked as a strict retained record alternative (`isStrictRetainedRecordDataAlt`), as an index-refining alternative (`isNativeIndexDataAlt`), or as a standard alternative. A standard alternative of an indexed GADT constructor (`isNativeIndexedDataAlt`) binds one extra trailing proof `CoVar`.

#### Indexed Constructor Proof Binder (`isNativeIndexedDataAlt`)

When the constructor is an indexed GADT constructor, the alternative binds the ordinary fields (existential variables first, then the runtime fields) followed by one fresh local `CoVar` `cv`. The scrutinee must have a supported native index `idx` (`isNativeIndexedCaseScrutinee`), and `nativeIndexedCon_maybe` must rebuild the constructor index `con` from the scrutinee type and the fields. Lint checks `varType cv = idx ~# con`. The variable `cv` scopes only over `rhs`.

#### Strict Retained Record Alternative (`isStrictRetainedRecordDataAlt`)

For a constructor of a strict retained record, the alternative binds the runtime fields followed by one fresh local `CoVar` `cv`. The first field is the witness and satisfies `isNativeOpaqueValueId`. The scrutinee must have a supported native index `idx`. The type of `cv` is `fam σ_1 ... σ_r idx ~# witness`, where `fam` is a closed witness-projection family that `isValidRetainedRecordWitnessFamily` accepts. See `Note [Unpacked ordinary fields in retained constructors]` in `GHC.Core.DataCon`.

#### Dependent Index-Refining Alternative (`isNativeIndexDataAlt`)

When the scrutinee `e` has a supported native index `idx = exprToNativeCaseIndex(e)` (such as `TermVarTy n` or a checked `TermAppTy` scrutinee), a `DataAlt` binds the constructor's runtime fields `x_1, ..., x_k` followed by one fresh trailing virtual nominal `CoVar`:

```text
   idx = exprToNativeCaseIndex(e)    K has type arguments σ_1 ... σ_r
   x_1, ..., x_k are fresh unrestricted native index Ids matching K's fields
   cv is a fresh local CoVar with type:
       idx ~# 'K σ_1 ... σ_r (TermVarTy x_1) ... (TermVarTy x_k)
   Γ, b :_π τ_scrut, x_1, ..., x_k, cv ⊢ rhs : τ_res | Δ_alt
   (exhaustiveness: alts contains DEFAULT or covers every DataCon of T)
  ------------------------------------------------------------------------------ (T-Case-Index)
        DataAlt K [x_1, ..., x_k, cv] -> rhs  is well-typed at τ_res
```

Each field `x_i` enters scope before `cv` is kind-checked, and `cv` scopes only over `rhs`. Exhaustiveness on proof-bearing `Case` expressions ensures that contradictory branch evidence is guarded by strict runtime case evaluation.

#### Native Index Alias Alternative (`isNativeIndexAliasAlt`)

When a `Case` names a computed index scrutinee `e` via its fresh unrestricted case binder `b`, a `DEFAULT` alternative can bind one fresh nominal `CoVar` equating `TermVarTy b` to `idx = exprToNativeCaseIndex(e)`:

```text
   idx = exprToNativeCaseIndex(e)    Rel(Γ) ⊢ idx : τ_scrut
   b is a fresh unrestricted native index Id    cv is a fresh local CoVar
   cv : (TermVarTy b) ~# idx
   Γ, b :_Many τ_scrut, cv ⊢ rhs : τ_res | Δ_alt
  ------------------------------------------------------------------------- (T-Case-Alias)
              DEFAULT [cv] -> rhs  is well-typed at τ_res
```

#### Runtime `Type` Pattern Matching

Pattern matching on `foreach (a :: Type) ->` lowers unadorned type branches (`Int -> ...`, `[Char] -> ...`, `_ -> ...`) against the runtime `TypeRep` witness and introduces a local nominal type equality coercion in each matched branch.

#### Case Usage Combination

The usage environment of `case e of b :_π ... { alt_1; ...; alt_m }` is `π · Δ_s + sup(Δ_1, ..., Δ_m)`, matching `lintCaseExpr`.

## 7. Enforcement in `GHC.Core.Lint`

Every formal judgment in Sections 3 through 6 maps directly to a checking function in `compiler/GHC/Core/Lint.hs`:

| Rule Group | `GHC.Core.Lint` Function(s) | Key Invariants Checked |
| :--- | :--- | :--- |
| Context & binders | `lintBinder`, `lintBinders`, `lintIdBndr`, `lintTyCoBndr` | Unique scope, kind/type well-formedness, multiplicity kind, let-var tracking (`markLetVars`). |
| Type kinding (`Γ ⊢ τ : κ`) | `lintType`, `lintArrow`, `lintForAllBody`, `checkScopedSelectorHead` | `TermVarTy` scope & unrestricted let-var rule (`isNativeOpaqueValueId`), `TermAppTy` head & domain kind, `ClassAppTy` scoped dictionary variable & operand/result kinds, `DepFunTy` non-vacuity & `Type` result, `DepDictTy` mode & `Type` result, `ExistsTy` `Type` binder kind & payload, `Matchability` kind, `TyLit` kinds, no `TyConApp`/`TermVarTy f` on left of `AppTy`. |
| Coercion typing (`Γ ⊢ γ : τ₁ ~_ρ τ₂`) | `lintCoercion`, `lintCoVarOcc` | Homogeneous `CoVar` and `Coercion` expression endpoints, `GRefl` nominal kind match, `TermAppCo` nominal argument & domain kind, `DepFunCo` nominal domain conversion & visibility/role match, `ForAllCo` matchability & `CoVar` constraints, `FunCo` role propagation, `SelCo` injectivity, `LRCo` `isMatchableFunTy`, `InstCo` kind match, `AxiomCo` role & rule verification, `SubCo` nominal input. |
| Expressions (`Γ ⊢ e : τ`) | `lintCoreExpr`, `lintLambda`, `lintCoreArgs`, `lintApp`, `lintValApp`, `lintRetainedArgument`, `lintCoreForAllArg` | `Pack`/`Unpack` witness kind & skolem escape, `DepFunTy` retained argument admissibility & source-table owner check, `DepDictTy` dictionary variable check, `Cast` representational role, `Coercion` homogeneous endpoints. |
| Dependent `Case` & telescopes | `lintCaseExpr`, `checkCaseAlts`, `lintCoreAlt`, `lintAltBinders` | Proof-bearing branch exhaustiveness, fresh field and trailing `CoVar` binders, `DEFAULT [cv]` alias equality, `dcTeleBndrs` + `dcEqSpec` binder interleaving. |
| Ticks | `lintCoreExpr` (`Tick`) | A `Breakpoint` tick checks each id in its id list as an occurrence. Other ticks add no check. |
| Graded linearity | `lintLinearBinder`, `checkLinearity`, `checkCaseLinearity`, `lintValArg` | Zero usage for types and coercions. Usage sub-multiplicity checks on lambdas, applications, lets, and case branches run only when `lf_check_linearity` is set: after the `CoreDesugar` pass, or when `-dlinear-core-lint` is given. Otherwise `ensureSubMult` does nothing and type equality ignores multiplicity. |

## 8. Simplifier, Source Equations, Plugins, and Interface Serialization

### 8.1 Simplifier, Core-to-Core Pipeline, and Plugins

- `GHC.Core.Dependent` classifies native dependent Core forms across `ScanPurpose` modes (`DetectNative`, `CheckGentle`, `CheckUserRules`, `CheckDepFunUnfolding`, `CheckErasedTypes`).
- Modules containing native dependent Core run `occurAnalyseNativeExpr` (retaining local bindings referenced in `TermVarTy`, `TermAppTy`, `ClassAppTy`, coercions, case result types, or stable unfoldings before dropping dead `NonRec` bindings) and `simpleOptNativeProgram` (performing capture-safe dependent beta-reduction on admissible variable/constructor indices and known-constructor case reduction while preserving lazy `let` sharing and rejecting general function eta-reduction).
- Validated `INLINE` and `INLINABLE` `DepFunTy` unfolding templates (`supportsNativeDepFunUnfolding`) serialize across `.hi` interfaces and specialize at call sites.
- Standard GHC plugins (`sourcePlugin`, `renamerPlugin`, `splicePlugin`, `tcPlugin`, `defaultingPlugin`, `holeFitPlugin`, and `installCoreToDos` Core-to-Core passes) run under Dependent Core Lint prior to post-optimization source-equation verification. Active `latePlugin` hooks, profiling cost-centre insertion, and the JavaScript backend reject native dependent Core.

### 8.2 Source Equations, Closures, and Compile-Time Evaluation

- When `-fwrite-source-equations` is active (on by default under `-XDependentTypes`), GHC certifies structural functions and closure-capturing higher-order traversals into closed type families (`SourceTable` `T:<name>` and defunctionalized `CheckedClosureSourceTable` families in `GHC.Tc.Gen.SourceTable` and `GHC.Tc.Gen.SourceClosure`).
- Certification runs in topological SCC order during module typechecking so later declarations in the same module reduce earlier functions in types. Before writing `.hi` interfaces (including under `-fno-code -fwrite-interface`), GHC re-verifies post-optimization Core (`matchesFinalSourceTable`) and tracks rewrite-rule dependencies per function.
- Functions returning `Data.Kind.Type` (`f :: D -> Type`) elaborate as large eliminations whose `type` right-hand sides populate `T:f :: D -> Type`.
- The export list of a `-XDependentTypes` module controls which equations its interface publishes (Eisenberg's thesis §4.4.6; `Note [Exporting function bodies]` in `GHC.Tc.Gen.SourceTable`). A function exported only as `f` gets a `T:f` without equations (`IfaceClosedTyFamTyCon Nothing`). An item `f (..)`, `module M` for the current module, or a missing export list keeps the equations. The owner keeps `IfSourceTableId`, so `T:f args` stays one stuck type in the defining module and in importers. The `D:T:f` axiom stays in the interface for casts in exposed unfoldings. A withheld function without a table gets `IfWithheldBodyId`; importers neither run its code nor read its unfolding in types. Import lists and re-exports do not change the published equations.
- Closed ground calls (`GHC.Tc.Gen.Splice`) execute via bytecode in the target interpreter when no open variables appear, and open symbolic calls reduce through bounded lazy WHNF readback (`GHC.Core.OpenWhnf` and `GHC.Tc.Gen.OpenTypeEval`). When `-fwrite-source-equations` is active at `-O0`, `GHC.Iface.Make` records eligible evaluation bodies in the optional extensible interface field `"ghc.type-eval-bodies.v1"` (`typeEvalBodiesField`) so `GHC.Tc.Gen.OpenTypeEval` and `GHC.Tc.Gen.SourceTable` can reduce imported 0-ary constants and `-O0` definitions without requiring provider `-O1` unfoldings. Large character-table axioms (such as `Data.Char` functions) serialize compactly in `"ghc.char-tables.v1"` (`charTablesField`).
- Under `-XDependentTypes` or when at least one `TcPlugin` is active, uncertified functions (including `DepFunTy` functions) receive `UninterpTableId Name TyCon !Bool` (`GHC.Types.Id.Info`), pairing the function with a deterministic equationless closed type family (`U:<occ>`) and a `Bool` recording whether the defining module withheld the body. Open term calls `f args` elaborate to `U:<occ>` instead of failing immediately, so retained arguments can refer to `f args` without certified source equations and solver plugins can test, rewrite, or refute open equalities.
- Totality checking (`GHC.Tc.Gen.Totality`) classifies local bindings (`total`, `total assuming TERMINATING (...)`, or `unknown`) and serializes verdicts in `ifIdTotality` on `IfaceId` when `-fwrite-totality` is enabled.

### 8.3 Interface Serialization (`.hi` and `.hie`)

- `IfaceType` encodes `IfaceDepFunTy` (visibility, `IfaceIdBndr`, body), `IfaceDepDictTy`, `IfaceExistsTy`, `IfaceTermVar` (`IfLclName`), `IfaceTermAppTy`, `IfaceClassAppTy`, arrow/quantifier `Matchability` annotations, and `IfaceTyLit` literals (`IfaceNumTyLit`, `IfaceStrTyLit`, `IfaceCharTyLit`, `IfaceIntPrimTyLit`, `IfaceWordPrimTyLit`, `IfaceBigNatPrimTyLit`, `IfaceFloatPrimTyLit`, `IfaceDoublePrimTyLit`) without writing raw `Unique`s to disk. `IfaceIdDetails` serializes `UninterpTableId` as `IfUninterpTableId IfExtName !Bool`, `IfaceConAlt` preserves virtual case-branch proof binders via `IfaceDataAltWithProof` and `IfaceOpaqueOrdinaryAltWithProof`, and `IfaceId` records `ifIdTotality`.
- Optional extensible interface fields carry `"ghc.type-eval-bodies.v1"` (`typeEvalBodiesField`) for `-O0` open-evaluation bodies and `"ghc.char-tables.v1"` (`charTablesField`) for compressed closed character-table axioms (`GHC.Iface.Ext.Fields`, `GHC.Iface.Binary`).
- Tidying assigns distinct local `OccName`s to nested `DepFunTy` binders before serialization. `IfaceToCore` allocates fresh local `Id`s on import, reconstructs virtual case-branch coercion binders from the scrutinee and `DataCon`, and runs Dependent Core Lint inside each imported native unfolding's `forkM` thunk.
- Interface fingerprints include `Matchability` metadata, retained constructor field binders, `dcTeleBndrs`, and published `SourceTable` axioms so downstream consumers recompile automatically when equations or signatures change.
- With `-fwrite-ide-info`, `.hie` files record retained binder visibilities and runtime index occurrences.

## 9. CorePrep, Erasure, Operational Semantics, and Soundness

### 9.1 ANF Conversion in `CoreToStg.Prep`

`GHC.CoreToStg.Prep` preserves Dependent Core typing through ANF conversion:

- `cpCloneBndr` updates `TermVarTy` references whenever a runtime `Id` is cloned.
- `mkEtaWW` substitutes fresh eta binders into dependent `DepFunTy` codomains.
- Computed retained arguments bind lazy ANF names paired with scoped nominal transport equalities (`DEFAULT [cv]` alias cases or local casts).
- Under `-dcore-lint`, Core Lint runs both before and after `CorePrep`.

### 9.2 Erasure to STG (`CoreToStg`)

`GHC.CoreToStg` defines the erasure translation from prepared Dependent Core to untyped STG:

- Types (`Type τ`), representational casts (`Cast e γ`; a nominal coercion enters a cast through `SubCo`), `Pack` wrappers, and `Unpack` type-witness binders erase completely.
- Trailing virtual alternative coercion binders (`DataAlt K [x_1, ..., x_k, cv]` and `DEFAULT [cv]`) erase completely.
- Retained `DepFunTy` binders and arguments remain ordinary runtime lambda parameters and call arguments (identical in calling convention to `FunTy`).
- Scoped `DepDictTy` binders remain ordinary runtime class dictionary parameters.
- Real constructor fields, ordinary zero-width coercion-token arguments (`Note [Coercion tokens]` in `GHC.CoreToStg`), strict `case` evaluation, and lazy runtime thunks are preserved.
- At `-O1` and above (`coreToStg_eraseTotalProofs` in `GHC.CoreToStg`), STG lowering can erase saturated `case` scrutinees calling total proof-returning functions whose result is an equality proof discarded after matching.

### 9.3 STG/Cmm Verification and Opt-In Lint Policy

- Under `-dstg-lint`, STG Lint (`lintStgAppReps`) checks runtime representation compatibility across erased `DepFunTy` spines before native code generation (Cmm/NCG/LLVM) or GHCi bytecode compilation. `-dcmm-lint` verifies the lowered Cmm representation.
- As for ordinary modules, whole-program Core Lint and STG Lint of a native dependent module run only under `-dcore-lint` and `-dstg-lint`. Lint of imported native unfoldings and of Core plugin output on retained Core always runs (`Note [Native Core Lint is opt-in]` in `GHC.Driver.Main.Passes`).

### 9.4 Operational Semantics and Soundness

Dependent Core inherits call-by-need operational semantics from System FC and Pico:

- Evaluation reduces head-position beta-redexes, `let` bindings, `case` scrutiny on constructors, and cast push rules (pushing representational casts across lambdas, applications, and constructor applications without inspecting erased types).
- Because casts erase to nothing in STG, cast-push reductions correspond to zero runtime steps.

The core dependent fragment is formalized and machine-checked in Dependent Haskell itself at `https://github.com/TharkunAB/dependent-haskell-core`. That formalization models telescopic contexts with `Rel(Γ)` relevance, structural index datatypes, constructor telescopes with retained fields and GADT equations, nominal and representational coercions with sound role tables, and call-by-name/lazy evaluation, and proves:

1. **Coercion consistency (`completeN`, `completeR`, and head-consistency corollaries)**: Every closed nominal or representational coercion relates two parallel-rewrite-joinable types. Distinct datatype constructors, promoted constructors, and type-former heads are provably disjoint (`closedCon`, `absurdClosed`, `rClosedDataEq`, `rClosedDataNotArr`, `rClosedArrNotPi`).
2. **Type preservation (`preserve`)**: Every operational step of a closed well-typed expression preserves its type, including pushing nominal and representational casts into constructor telescopes.
3. **Progress (`progress`)**: Every closed well-typed expression is either a value or takes an operational step; absurd branches (`EAbsurd`) are unreachable in closed programs by nominal consistency.
4. **Type erasure simulation (`irrelSubst`, `eraseStep`, `eraseSteps`, `typesDoNotBlock`)**: Well-typed expressions do not depend at runtime on erased type or coercion variables. Erasing all types, coercions, and casts simulates every typed step in zero or one runtime step, and types never block runtime evaluation.

GHC features beyond the mechanized kernel — graded multiplicities (`GraD`), first-class existentials (`ExistsTy`), matchability (`Matchability`), scoped class dictionaries (`DepDictTy`/`ClassAppTy`), unboxed representations, and `SourceTable` certification — follow the corresponding published metatheory in Section 10 and are checked dynamically at compile time by `GHC.Core.Lint`.

## 10. Historical Provenance and References

The Core binder representation builds on Richard Eisenberg's 2014 `nokinds-pi` prototype branch (`b64ef80f8002727422c05092f429c38d0527ed0b`), extended to modern GHC with explicit `TermVarTy`/`TermAppTy`/`ClassAppTy` indices, `DepDictTy`, `ExistsTy`, `Matchability`, homogeneous primitive equality (`#17368`), call-by-need ANF lowering, and certified source equations:

- Richard A. Eisenberg, *Dependent Types in Haskell: Theory and Practice*, PhD dissertation, University of Pennsylvania, 2016.
- Stephanie Weirich, Antoine Voizard, Pedro Henrique Azevedo de Amorim, and Richard A. Eisenberg, *A Specification for Dependent Types in Haskell*, Proc. ACM Program. Lang. 1 (ICFP), Article 31, 2017.
- Stephanie Weirich, Pritam Choudhury, Antoine Voizard, and Richard A. Eisenberg, *A Role for Dependent Types in Haskell*, Proc. ACM Program. Lang. 3 (ICFP), Article 101, 2019.
- Csongor Kiss, Tony Field, Susan Eisenbach, and Simon Peyton Jones, *Higher-Order Type-Level Programming in Haskell*, Proc. ACM Program. Lang. 3 (ICFP), Article 102, 2019.
- Pritam Choudhury, Harley Eades III, Richard A. Eisenberg, and Stephanie Weirich, *A Graded Dependent Type System with a Usage-Aware Semantics*, Proc. ACM Program. Lang. 5 (POPL), Article 50, 2021.
- Richard A. Eisenberg, Guillaume Duboc, Stephanie Weirich, and Daniel Lee, *An Existential Crisis Resolved: Type Inference for First-Class Existential Types*, Proc. ACM Program. Lang. 5 (ICFP), Article 64, 2021.
- Paulette Koronkevich, Ramon Rakow, Amal Ahmed, and William J. Bowman, *ANF Preserves Dependent Types up to Extensional Equality*, JFP 32, e12, 2022.
- GHC Proposals #242 (*Matchability*), #281 (*Visible forall in types of terms*), #378 (*Design for Dependent Types*), draft GHC Proposal #473 (*First-Class Existentials*), and GHC issue #17368 (*Homogeneous Equality*).
- Mechanized Dependent Core soundness formalization: `https://github.com/TharkunAB/dependent-haskell-core`.

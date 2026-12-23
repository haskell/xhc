# Spec (PROVISIONAL): visible class variables in class methods

> **PROVISIONAL.** This spec is a working design for the fork. It is not a GHC
> proposal and has no committee approval. Before this feature becomes part of
> the language, it needs a proper GHC proposal. The proposal may change any
> decision below. An implementation that follows this spec is experimental and
> stays behind its own extension flag.


Card: visible-class-variables (Serokell roadmap). Upstream: GHC issues
[#25352](https://gitlab.haskell.org/ghc/ghc/-/issues/25352) ("Visible forall in class
methods", Henrique Santana de Almeida, 2024-10-07) and [#26247](https://gitlab.haskell.org/ghc/ghc/-/issues/26247)
("RequiredTypeArguments doesn't work with classes"); GHC Proposal PR
[#267](https://github.com/ghc-proposals/ghc-proposals/pull/267) "Class method headers
(reordering class variables, visible forall in classes)", open, label "Needs revision".
Status in the fork: implemented behind `-XClassMethodHeaders` (see [ROADMAP.md](../ROADMAP.md)).
Date: 2026-11-30. This is the design specification of the implemented feature.

## 1. Problem

A class method whose type does not mention the class variable needs a type argument at
every call site:

```haskell
class Bits b where
  bitSize :: Int
-- bitSize :: forall b. Bits b => Int      (needs AllowAmbiguousTypes)
x = bitSize @Int
```

With RequiredTypeArguments (Proposal #281) the natural API is `bitSize Int`, so `b` should
be a visible argument of `bitSize`. There is no way to say this today:

- `bitSize :: forall b -> Int` inside `class Bits b` binds a new `b`, which shadows the class
  variable. The method is then ambiguous (GHC-39999). #25352: "a class method with `forall
  tv ->` will introduce a new `tv` visibly quantified type variable named `tv` even if the
  class definition contains a `tv` type variable shadowing the existing one".
- `bitSize b :: Int` (the #267 form) is a parse error (GHC-94426). Cause:
  `Parser.y:3061-3068` (`sigdecl: infixexp '::' sigtype`) calls `checkValSigLhs`
  (`Parser/PostProcess.hs:1683-1695`), which accepts only a bare variable.
- The workaround works: `bitSize :: forall b' -> (b' ~ b) => Int` (#25352, #267
  "Motivation"). It adds an equality constraint and a second name.

The selector type is built by `mkDictSelId` (`GHC/Types/Id/Make.hs:372-386`):
`sel_ty = forall tyvars. C tyvars => res_ty`, where `tyvars` are the binders of the class
data constructor (`dataConUserTyVarBinders`). So every method quantifies over every class
variable, invisibly, in the class header order.

## 2. Design sources

1. **#378**, section "Quantifiers": "A key aspect of a dependently typed language is that
   these three can be chosen independently" (dependence, visibility, erasure). A class
   variable is a dependent, erased quantifier of each method; its visibility should be the
   programmer's choice. #378 says nothing about classes.
2. **#281**: `forall a ->` in types of terms. It does not mention classes. #26247 (David Feuer,
   2025-07-29) states the gap: "It's fairly common these days for a class method to
   require a type argument ... I'd love if there were a way to write the class so the
   method itself has the required type argument."
3. **#267** (Vladislav Zavialov, the implementer of RequiredTypeArguments), not accepted:
   - Syntax: `sighdr -> var (sigbndr_1 ... sigbndr_n)`, `sigbndr -> tyvar | @tyvar`, used as
     `gendecl -> sighdrs :: [context =>] type`.
   - "A class method header, if present, must bind every class variable mentioned in the
     class declaration header, and must bind it exactly once." "No other variables can be
     bound in the class method header."
   - "variables bound as `@a` are quantified with `forall a.`, and variables bound as `a` are
     quantified with `forall a ->`." "the order of quantifiers matches the order of binders
     in the class method header." "Class variables bound in methods always precede other
     arguments."
   - Instances: "method definitions *must* explicitly write out instantiations of visible
     class variables" (`instance D Int where g Int = 42`), and *may* write the invisible ones
     (`f @Int = 42`). "The type in the method equation must be identical to the one in the
     instance head." "These bindings are a part of the left-hand side and cannot be
     lambda-bound."
   - Rationale for the restrictions ("Limitations"): "the field types `fsig` and `gsig`
     correspond exactly to the class method types. Reordering or changing the visibility of
     class variables maintains this property, while adding new variables does not."
   - (Reasons for "Needs revision": see §8.)
4. **#448** (Modern Scoped Type Variables): `@a` binders in function equations; #267 relies
   on them for `f @Int = 42` in instances.
5. **#425** (Invisible binders in type declarations) and associated type headers: #267 makes
   method headers look like associated type headers (`type F @b c @a`), which already exist.
6. **Thesis** §4.2.3 "Visibility": "visibility is a quality only of source Haskell. All
   arguments are always 'visible' in Pico." So the change is source-level; the dictionary and
   the Core of method calls do not change.
7. **Other languages**: see §8.

Decision: adopt #267's class method headers as the fork's design, behind the extension
`ClassMethodHeaders` (the #267 name), and document it as a fork extension of an unaccepted
proposal. Reasons: it is the only written design; its author implemented
RequiredTypeArguments; it keeps the dictionary unchanged, so the change is local to
signatures, selectors and instance method equations; and it gives per-method control, which
#378's independence principle asks for. #26247's alternative (a visibility on the dictionary
constructor, so per class, not per method) is discussed in §7.

## 3. Surface syntax

```haskell
{-# LANGUAGE ClassMethodHeaders, RequiredTypeArguments #-}
class Bits b where
  bitSize b :: Int                    -- bitSize :: forall b -> Bits b => Int
  popCount  :: b -> Int               -- unchanged: forall b. Bits b => b -> Int

class C a b c where
  f @b c @a :: (a, b, c) -> Bool      -- f :: forall b. forall c -> forall a. C a b c => ...
```

- A header is allowed only in a class body (validity check: "the binders are only used in
  class method signatures and are disallowed in function signatures", #267 Syntax).
- A header binds every class variable exactly once; `@a` makes it invisible, `a` visible.
- `bitSize, size b :: Int` is not allowed when the headers differ; each `sighdr` in a group
  has its own binders (#267 grammar: `sighdrs -> sighdr_1 , ... , sighdr_n`).
- Inline kind annotations (`f (a :: k) :: ...`) are not allowed (#267 "Limitations" 3).
- Under `-XDependentTypes`, `foreach` class variables are out of scope (§6, Q4).

## 4. Static semantics

### 4.1 Class declaration

1. Parse `sighdr :: sigtype` in class bodies. The parser change: `checkValSigLhs` accepts
   `var binders` when the signature is in a class body; elsewhere it reports the current
   error with a hint.
2. Rename: each header binder must be a class variable. Report an error for a missing,
   repeated or non-class binder (#267 rules 2 and 3).
3. The method's field type is the type after `::`, checked as today, with the class
   variables in scope. The dictionary data constructor and its field types do not change.
4. The method's selector type is
   `forall hdr_binders. C class_vars => field_ty`
   where `hdr_binders` are the class variables in header order, each with `Specified` or
   `Required` visibility. "The variables may not be quantified out of dependency order"
   (#267 rule 6): a kind variable must come before a variable whose kind mentions it.
5. Without a header, the selector type is as today (`forall class_vars.` in class order,
   Specified).

### 4.2 Call sites

`bitSize Int` is an ordinary application of the selector at
`forall b -> Bits b => Int`, typed by ITVDQ-T2T (#281 Part II item 8). `bitSize @Int` is
an error, as for any visible binder. No change to the solver: the class constraint is
solved from the instantiated `b` as today.

### 4.3 Instances

```haskell
instance Bits Int where
  bitSize Int = 64           -- must write the visible class variable
  popCount x  = ...          -- unchanged
```

1. For a method with visible class variables, each equation starts with one argument per
   visible class variable, in header order. Each argument is a type (via `t2t`) that must be
   equal to the instance head's type for that class variable (#267 rule 8). It is a check,
   not a pattern match: it binds nothing new and is not a runtime argument.
2. An invisible class variable may be written as `@ty` (#267 rule 7, #448). It must also be
   equal to the instance head's type.
3. The instance method binding (`$cbitSize`) has the field type at the instance types, as
   today (`Int`). The checked type arguments are dropped after the check.
4. `bitSize = \ (type Int) -> 64` is an error: "the visible class variable is not bound on the
   left-hand side" (#267 "Effect and Interactions").

### 4.4 Default methods

#267 does not cover default methods. This spec decides:

1. A default method equation in the class body follows the instance rule: it binds each
   visible class variable on the left, as a variable, which refers to the class variable:
   `bitSize b = finiteBits b`. The bound name must be the class variable's name or `_`.
2. `default` signatures (`DefaultSignatures`) may have a header with the same binders as the
   method's header: `default bitSize b :: FiniteBits b => Int`. The visibility and order
   must be equal to the method's header, so that the default method and the method have
   the same calling convention.
3. The default method Id (`$dmbitSize`) is internal; it keeps invisible binders, and the
   instance that uses it applies it with `@ty` as today.

### 4.5 Deriving

- `GeneralizedNewtypeDeriving` and `DerivingVia` generate method bindings with `coerce` and
  type applications of the method (`meth @rep_ty`). For a visible class variable they must
  generate `meth (type rep_ty)` and an equation `meth (type new_ty) = ...` (§4.3). Same for
  `DeriveAnyClass` (default methods).
- Stock deriving does not generate methods whose types omit the class variable, except for
  classes that a user cannot give a header (`Eq`, `Show`, ...): unchanged.

## 5. Elaboration to Core

- **Dictionary.** Unchanged: the data constructor, its fields, the `ClassOp` selection rule
  (Note [ClassOp/DFun selection]) and instance dictionaries.
- **Selector.** `mkDictSelId` builds `sel_ty` from the method's header binders instead of
  `dataConUserTyVarBinders`. The selector's Core right-hand side (`mkDictSelRhs`) is a type
  lambda, whose Core type has Specified binders (Note [Required foralls in Core],
  `GHC/Core/TyCo/Rep.hs`). If the header has a Required binder or a different order, the
  right-hand side gets a cast (flags) or reorders its type lambdas. Use the data constructor
  wrapper code (Note [Flag cast in data con wrappers], `GHC/Core/DataCon.hs`) for the flags.
- **Interface.** `IfaceClassOp` must store the header (binder order and visibility). It
  stores the method type "*not* quantified over the class variables"
  (`GHC/Iface/Syntax.hs:346-352`), and the importer rebuilds the selector type with
  `mkDictSelId`. Interface format change: yes.
- **Template Haskell.** `SigD` in a class body needs the header. Option: a new
  `ClassMethodHeaderD Name [TyVarBndr Specificity-or-visibility] Type`, or reify the method as
  `SigD name full_selector_type` (the generated type) and accept a `forall b ->` that binds a
  class variable only in TH-generated code. Open question Q6.

## 6. Interaction with DependentTypes and other extensions

- **`foreach` class variables.** #25352: "in the future assuming `foreach tv.` and `foreach
  tv ->` are introduced we probably should be able to control how a class variable is
  quantified in each method". A retained class variable makes it a runtime argument of the
  method. The dictionary for `Bits b` does not contain `b` at run time, so the instance
  method would have to receive it as an argument: `bitSize :: foreach b -> Bits b => Int`
  with an instance equation that can match on `b`. This is a new kind of class (a
  dependent class). Out of scope for version 1 (Q4).
- **`forall b ->` in a method type.** Unchanged: it binds a new variable (backward
  compatible; #25352's report stays the behaviour without a header). A header is the only
  way to make a class variable visible.
- **Associated types.** Headers already exist for associated types (`type F @b c @a`); the
  method header mirrors them (#267 "Effect and Interactions").
- **QuantifiedConstraints, FunctionalDependencies.** No interaction: they concern the
  constraint, not the selector.
- **MultiParamTypeClasses.** Supported by the header rule: every class variable once.
- **`-XDependentTypes`** (fork): the extension is independent; with `-XDependentTypes`, T2T
  name resolution and `NoListTuplePuns` apply to the type arguments at call sites.

## 7. Alternatives

- **A. #267 headers (chosen).** Per method, order and visibility.
- **B. Reinterpret `forall b ->` that names a class variable.** Rejected: it changes the
  meaning of valid code (today it shadows), and `forall b.` would then need the same rule.
- **C. Sugar for the equality workaround** (`bitSize b :: ty` elaborates to `forall b' ->
  (b' ~ b) => ty`). Cheaper (no interface change), but the selector type
  differs from #267's (`forall b. forall b' -> ...`), an extra invisible `b` remains, error
  messages show the equality, and the boxed equality is a runtime argument (Zavialov, #267
  comment 2106374462). Use only as a stop-gap.
- **F. Lean's default.** Make a class variable visible in a method exactly when it does not
  occur in the method type (§8, Lean `inferImplicit`). It needs no syntax, but it changes the
  type of every existing ambiguous method (`bitSize @Int` breaks), so it could only be an
  opt-in extension, and it gives no control over order. Not chosen; it could be a later
  default for classes declared under `-XDependentTypes`.
- **D. #26247: visibility on the dictionary constructor** (`class C :: Type -> Constraint
  where forall a -> { meth :: String } -> C a`). Per class, not per method; a new class
  declaration syntax. More general for dictionary-passing views, but larger.
- **E. Proposal #148 "Top-level signatures"** (the alternative named by #267): a top-level
  signature for a method outside the class. Not pursued upstream.

## 8. Other languages and the #267 discussion

Sources for this section: the URLs below, read on 2026-11-30. The #267 comment ids and
quotes were checked against the GitHub API. The Lean facts include a test with Lean
4.36.0.

- **#267 discussion** ([PR #267](https://github.com/ghc-proposals/ghc-proposals/pull/267),
  label "Needs revision", last updated 2024-05-30):
  - 2019: Simon Peyton Jones: "it looks feasible to me, but I'm a bit unconvinced about the
    cost/benefit ratio" (comment 527049407).
    Richard Eisenberg: "The wrapper workaround fully nabs this" (528445375); in 2020 he
    judged that the costs are not recouped (578860258).
  - 2024-05-12: Vladislav Zavialov revived it after GHC 9.10, with users' workaround
    `sizeOf :: forall a' -> a ~ a' => Int` (2106356769). He wrote: "this is a gaping hole in
    the design of `RequiredTypeArguments`", and "the equality constraint has a performance
    overhead because it's not erased" (both in 2106374462).
  - Simon Peyton Jones (2024-05-13): "RequiredTypeArguments strengthens the case. I'm still
    unconvinced about changing instance declarations." (2106935466); 2024-05-30: "not yet
    convinced that the pain ... is worth the gain" (2139794319).
  - Richard Eisenberg (2024-05-27, 2133700201) is more positive, but wants more: class
    variables after other arguments (`fromInteger :: Integer -> forall a. Num a => a`),
    inferred binders, and kind-annotated binders.
  - Jakob Bruenker (2140880288): it would remove the remaining uses of `AllowAmbiguousTypes`
    in his code.
  - No comment states why the label is "Needs revision". The open points are the instance
    declaration change (SPJ) and the extra forms (Eisenberg).
- **Lean 4.** "Each method takes the corresponding instance as an instance-implicit
  parameter" ([reference, Class Declarations](https://lean-lang.org/doc/reference/latest/Type-Classes/Class-Declarations/)).
  A class parameter is implicit in a projection only if it occurs in an explicit domain of
  the field type (`Lean.Expr.inferImplicit`, applied in
  [Elab/Structure.lean](https://github.com/leanprover/lean4/blob/master/src/Lean/Elab/Structure.lean)).
  So `class Bits (b : Type) where bitSize : Nat` gives
  `@Bits.bitSize : (b : Type) → [self : Bits b] → Nat`, and `Bits.bitSize Nat` works; with
  `bitSize : b → Nat` the parameter is implicit. A binder override on the field
  (`bitSize (b) : Nat`) makes a parameter explicit
  ([Zulip, mathlib4](https://leanprover-community.github.io/archive/stream/287929-mathlib4/topic/Making.20variable.20in.20class.20field.20explicit.html)).
  So Lean has per-method control, and a default that makes an undetermined class parameter
  explicit. Background: projections of a structure take its parameters implicitly
  ([Theorem Proving in Lean 4, Structures and Records](https://lean-lang.org/theorem_proving_in_lean4/Structures-and-Records/)).
- **Idris 2.** "By default parameters that are not explicitly ascribed a type in an
  interface declaration are assigned the quantity 0", so they are erased in method
  definitions ([tutorial, Interfaces](https://idris2.readthedocs.io/en/latest/tutorial/interfaces.html)).
  The interface parameter of a method is implicit; a user supplies it as a named implicit
  argument (`{a = Int}`, per a mailing-list thread; not verified). There is no per-method
  visibility in the interface declaration.
- **Agda.** "The parameters A and B are implicit arguments to the projection functions"
  (`Pair.fst : {A B : Set} → Pair A B → A`,
  [record types](https://agda.readthedocs.io/en/latest/language/record-types.html)); an
  instance argument supplies the record. No per-field visibility of record parameters.

Summary: Lean is the precedent: per-method control of a class parameter's visibility, with
the explicit form chosen automatically when the parameter does not occur in the method
type. Idris 2 and Agda keep parameters implicit. The #267 header gives the per-method
control of Lean's binder override, with GHC's convention that the default stays invisible.
Lean's automatic default is alternative F in §7.

## 9. Open questions

- **Q1.** #267 needs revision. If upstream changes the syntax (for example to `bitSize ::
  forall b -> ...` with a different binding rule), the fork must migrate. Keep the extension
  name `ClassMethodHeaders`, and mark it experimental in the user's guide. The committee's
  open points (§8): SPJ is not convinced about the change to instance declarations (§4.3);
  Eisenberg wants class variables after other arguments (`fromInteger :: Integer -> forall
  a. Num a => a`), which #267 rule 10 forbids. Version 1 follows #267; allowing a header
  binder after other arguments would need the method's field type to change, which #267's
  "Limitations" rejects.
- **Q2.** Default methods and `DefaultSignatures` (§4.4) are this spec's choice, and the
  fork implements them. #267 is silent. Test: `VisibleClassVarsBadDefaultSig`.
- **Q3.** Instance equations take a type pattern, and `_` is allowed (§4.3). #267 says the
  type "must be identical". Tests: `VisibleClassVarsWildcards`, `VisibleClassVarsWildcardsFail`.
- **Q4.** `foreach` class variables (dependent classes). Separate design.
- **Q5.** `deriving` works with DeriveAnyClass, GeneralizedNewtypeDeriving and DerivingVia.
  Tests: `VisibleClassVarsDeriveAnyClass`, `VisibleClassVarsGndClient`, `VisibleClassVariables`.
- **Q6.** Template Haskell representation.

## 10. Test plan

All tests use `-dcore-lint`; run tests at `-O0`, `-O1` and in GHCi.

should_compile:
1. `class Bits b where bitSize b :: Int`; `instance Bits Int where bitSize Int = 64`;
   `x = bitSize Int`; `y = bitSize (type Bool)`.
2. Reordering and mixed visibility: `f @b c @a :: (a, b, c) -> Bool`; uses `f @B C`
   and instance equations with `@B C`.
3. Optional `@ty` for an invisible class variable in an instance method.
4. A default method with a header binder; `DefaultSignatures` with a header.
5. `GeneralizedNewtypeDeriving` and `DerivingVia` for a class with a visible class variable.
6. Cross-module use (interface round trip).
7. A method without a header in the same class (unchanged type).

should_fail:
8. A header that misses a class variable, repeats one, or binds a non-class variable.
9. A header outside a class body.
10. An instance equation without the visible type argument; with a wrong type; with a
    lambda-bound type (`bitSize = \ (type Int) -> 64`).
11. `bitSize @Int` at a call site (visible binder used with `@`).
12. A header out of dependency order (`f b @k` where `b :: k`).
13. Without `-XClassMethodHeaders`: the current parse error, with a hint.

should_run:
14. Print `bitSize Int` and `bitSize Bool` through two instances, also across modules.

## 11. Size and plan

- Size: L-XL (parser, renamer, `tcClassSigs`, `mkDictSelId`, `IfaceClassOp`, instance
  method checking, default methods, deriving, TH). Interface change: yes.
- Order of commits: (1) store a header in `ClassOpItem`/`IfaceClassOp` with no syntax, so
  selector types are unchanged; (2) parser and renamer; (3) selector types and call sites;
  (4) instance and default method equations; (5) deriving; (6) TH; each with tests.
- The fork implemented the #267 syntax. Alternative C is not used.

# Spec (PROVISIONAL): visible forall in pattern synonyms

> **PROVISIONAL.** This spec is a working design for the fork. It is not a GHC
> proposal and has no committee approval. Before this feature becomes part of
> the language, it needs a proper GHC proposal. The proposal may change any
> decision below. An implementation that follows this spec is experimental and
> stays behind its own extension flag.


Card: visible-forall-in-pattern-synonyms (Serokell roadmap). Upstream: GHC issue
[#23704](https://gitlab.haskell.org/ghc/ghc/-/issues/23704) ("Visible forall in pattern
synonyms"). The fork supports the prefix forms and the suffix rule in
section 3.1. See [ROADMAP.md](../ROADMAP.md) for the corresponding tests.

## 1. Problem

GHC accepts a visible `forall` in the type of a data constructor (Proposal #281, Part I,
item 7), so we can write

```haskell
data T a where
  MkT :: forall a -> a -> T a
```

and match on it with a type pattern: `f (MkT a x) = ...`. A pattern synonym for `MkT` is
rejected:

```haskell
pattern P :: forall a -> a -> T a
pattern P a x = MkT a x
-- GHC-18365: The pattern synonym 'P' has two arguments
--            but its type signature has 2 fewer arrows
```

The #23704 description (Vladislav Zavialov, 2023-07-20) says: "The interaction between `PatternSynonyms` and
`RequiredTypeArguments` simply hasn't been discussed or specified anywhere." It also says:
"If we are able to define data constructor `MkT`, then we should also be able to define a
synonym for it." The goal of this spec: `P Int x` works as a pattern and as an expression,
in the same way as `MkT Int x`.

Cause in the fork:

- `GHC/Tc/TyCl/PatSyn.hs:406-408` (`tcCheckPatSynDecl`): `tcSplitFunTysN decl_arity
  sig_body_ty` splits only function arrows. `forall a ->` is a visible `ForAllTy`, so the
  arity check fails.
- `GHC/Core/PatSyn.hs`: `psUnivTyVars, psExTyVars :: [InvisTVBinder]` can only hold
  invisible binders, and only as two prefixes. `psArgs :: [FRRType]` holds term argument
  types.
- `GHC/Iface/Syntax.hs` (`IfacePatSyn`) has the same shape.
- `GHC/Rename/Bind.hs` (`rnPatSynBind`): the arguments of a pattern synonym are term
  variables. There is no form for a type argument.

## 2. Design sources

In order of authority:

1. **#378** (Design for Dependent Types), section "Quantifiers": "A key aspect of a
   dependently typed language is that these three can be chosen independently"
   (dependence, visibility, erasure). Every quantifier form should be available in every
   place where a quantifier can occur. #378 says nothing about pattern synonyms.
2. **#281** (Visible forall in types of terms), Part I item 7 "Data constructors": `forall
   a ->` is allowed in data constructor types, for universals and existentials. "Pattern
   matching on a data constructor `MkT :: forall a -> ...` implies the use of type patterns
   in positions that correspond to required type parameters", and "the rules for checking
   type patterns in constructors are derived from the rules for checking type abstractions
   `@a`" of #448. Part II item 8: the type checking rule for patterns invokes `t2t` "when the
   function or constructor has a visible forall in its type". Item 10: a pattern in a
   `forall a ->` position binds a type variable in the term namespace (`f (MkEx a x) = show
   (x :: a)`). #281 does not mention pattern synonyms.
3. **#448** (Modern Scoped Type Variables), the specification items on pattern synonyms:
   - "Type applications in constructor patterns must correspond to `forall … .`
     quantifications in the declared constructor or pattern synonym type. (Right now,
     pattern synonyms require all such quantifications to occur before any term arguments,
     but accepted proposal #402 allows these quantifications to occur in any order in data
     constructors.)"
   - "A visible type abstraction in a pattern synonym binding that lacks a type signature is
     rejected."
   - In the pattern part (`pattern P <- pat`), `@a` binders after the name "correspond to a
     prefix of the specified universal type variables". "Existentials are excluded here
     because an existential type variable is bound by the pattern in the right-hand side."
   - In the expression part (`where P = expr`), `@a` binders "correspond to a prefix of the
     concatenation of the specified universal and specified existential type variables",
     because "a pattern synonym used as an expression takes existentials as arguments from
     call sites".
   - Such a binding "must be written in prefix notation, not infix".
4. **#402** (Stable GADT constructor syntax): data constructor types may interleave
   quantifiers and arguments. #448 records that pattern synonyms do not have this yet.
5. **Thesis** (Eisenberg 2016), §4.2.3 "Visibility": "visibility is a quality only of
   source Haskell. All arguments are always 'visible' in Pico." §6.2 "Haskell grammar":
   pattern synonyms are part of the rich pattern syntax that a preprocessor translates
   before elaboration. So the change is a source-level change. The Core representation
   needs no new construct.
6. **Other languages**: see §8.

Serokell's progress report lists "VDQ in pattern synonyms" (#23704) as future work, next to
#18389 ([Serokell's work on GHC: dependent types, part 5](https://serokell.io/blog/serokell-s-work-on-ghc-dependent-types-part-5)).
The discussion threads of #23704 and #18389 could not be read: GitLab blocks automated
access to issue pages, and its API needs a login. Only the issue descriptions are quoted.

The design below is the visible counterpart of #448's `@a` binders for pattern synonyms, in
the positions that #448 already defines, with the pattern rules of #281 item 7 and item 10.

## 3. Surface syntax

### 3.1 Signature

A visible binder may appear in the two quantifier groups of a pattern synonym signature:

```haskell
pattern P :: forall univ_tvs.   req_theta  =>     -- universals: '.' or '->'
             forall ex_tvs.     prov_theta =>     -- existentials: '.' or '->'
             arg1 -> ... -> argn -> res
```

Each group may use `forall a.`, `forall a ->`, or a sequence of both, in any order inside
the group. Examples:

```haskell
pattern P  :: forall a -> a -> T a                              -- visible universal
pattern Ex :: forall. () => forall a -> Show a => a -> Box      -- visible existential
pattern Q  :: forall a. forall b -> (a, b) -> U a b             -- mixed universals
```

The fork supports both quantifier groups before term arguments and
interleaved groups after term arguments. Proposal [#402][proposal-402]
lists interleaved pattern synonyms as future work. The rules below
for interleaved pattern synonyms are part of this fork's provisional design.

A prefix pattern synonym can place a `forall` or a provided context after a
term arrow, as in `pattern Context :: Int -> forall a -> Show a => a -> T a`
or `pattern LateEx :: Int -> forall a -> Show a => a -> ShowBox`. Each late
binder scopes over the following arguments, contexts, and result:

- A late binder that occurs in the result (or its kind) is a late universal.
  The result must determine it injectively, and its kind must not mention an
  existential variable (otherwise GHC rejects the declaration with `GHC-83607`).
- A late binder that does not occur in the result is a late existential. The
  right-hand side pattern must bind every visible late existential.
- A context after a term arrow is a late provided context. When matching on the
  pattern synonym, its evidence enters scope only for the arguments that follow
  it and the match body, never for earlier arguments.

Check the kinds of late binders in source order. The builder, matcher, Template
Haskell reification, and interface serialization (`PatSynLateStep`) preserve
the written step order across modules. The two leading context groups retain
their existing scope. A parenthesized higher-rank result, or a qualified result
that is not split by the declared arity, retains its existing interpretation.

[proposal-402]: https://ghc-proposals.readthedocs.io/en/latest/proposals/0402-gadt-syntax.html#future-work

### 3.2 Left-hand side

The left-hand side lists one argument for each visible binder and each term
argument in signature order. A visible-binder argument is a variable (or
`type a`, or `_`). It binds a type variable in the term namespace (#281
item 10):

```haskell
pattern P a x = MkT a x                     -- implicitly bidirectional
pattern Ex a v <- MkEx a v                  -- unidirectional
pattern Ex' a v <- MkEx a v where
  Ex' b w = MkEx b w                        -- explicitly bidirectional
```

`@a` binders (#448) for invisible binders may be mixed in, in signature order:
`pattern Q @a b p = ...` for `Q :: forall a. forall b -> ...`.

A pattern synonym with a visible binder must have a type signature and must be declared in
prefix form (both follow #448). Record pattern synonyms may not have visible binders,
because a type argument has no field label (Q5).

### 3.3 Use sites

```haskell
f :: T Int -> Int
f (P Int x) = x          -- pattern: Int is a type pattern, checked against the universal
f (P t x)   = ...        -- pattern: binds t (#281 item 10)

g :: Int -> T Int
g x = P Int x            -- expression: Int is a required type argument (ITVDQ-T2T)
```

The `type` herald works in both places: `P (type Int) x`.

## 4. Static semantics

Notation: `P` has signature `forall U. req => forall E. prov => args -> res`, where `U` and
`E` are telescopes of binders with a visibility flag each.

### 4.1 Checking the declaration

1. Split the signature into the universal telescope, required theta, existential telescope,
   provided theta, term argument types and result type. A visible binder counts towards the
   declared arity. This replaces `tcSplitFunTysN decl_arity` with a split that consumes one
   telescope entry per LHS argument.
2. **Pattern part** (`pattern P xs <- pat` or the implicit form). The LHS arguments for
   visible universals bind names for the universal type variables, as #448's `@a` does for
   specified universals. They need not be bound by `pat`. The LHS arguments for visible
   existentials name existential type variables. `pat` must bind them, for example as a type
   pattern of a constructor with a visible binder (`MkEx a v`) or in a pattern signature
   (`(v :: a)`). This is the same rule as for term arguments: each LHS term variable must be
   bound by `pat`.
3. **Expression part** (the implicit form, or `where P xs = e`). The LHS arguments for all
   visible binders (universal and existential) are bound like the arguments of a function
   with a signature `forall U E. req => prov => args -> res`: by #281 Part I item 4, "the
   `x` is a fresh skolem".

### 4.2 Pattern use `P t1 .. tk p1 .. pn`

1. Instantiate the universals from the scrutinee type, as today.
2. For each visible universal binder `a`, the argument `ti` is mapped by `t2t` to a type
   pattern and checked against the instantiation of `a`. This is the rule for type patterns
   in data constructor patterns (#281 item 7, example 6: `MkU (type (Maybe a))` against
   `U (Maybe Int)` binds `a := Int`). It does not affect whether the match succeeds (#448:
   "Type applications in constructor patterns do not affect whether the pattern-match is
   successful").
3. For each visible existential binder `b`, the argument is a type pattern that binds the
   existential skolem, as for `MkEx a x` (#281 item 10).
4. Check `p1 .. pn` against the instantiated term argument types, with the provided theta as
   Givens, as today.
5. Arity: a pattern use must supply every visible binder (a missing one is an arity error, as
   for a missing term argument).

### 4.3 Expression use `P t1 .. tk e1 .. en`

The builder has the user-visible type `forall U. req => forall E. prov => args -> res`, with
the visible binders kept visible. Application uses the ordinary rules, including ITVDQ-T2T
(#281 Part II item 8) for the visible binders. Nothing special is needed at use sites.

### 4.4 Invariants

- A visible binder is erased (`forall`), as in #281 Part I item 6.
- `psUnivTyVars ++ psExTyVars` keep the user order and the user visibility, as
  `dcUserTyVarBinders` does for data constructors (Note [DataCon user type variable
  binders], `GHC/Core/DataCon.hs`).

## 5. Elaboration to Core

The Core of a pattern synonym does not change, only the flags on two types.

- **PatSyn record.** `psUnivTyVars, psExTyVars :: [TyVarBinder]` (was `[InvisTVBinder]`).
  `patSynSig`, `patSynArity` (counts visible binders), `pprPatSynType` and the error
  messages follow.
- **Matcher.** Unchanged shape:

  ```
  $mP :: forall (rep :: RuntimeRep) (r :: TYPE rep) U.
         req => res -> (forall E. prov => args -> r) -> ((# #) -> r) -> r
  ```

  All binders get the Core flag Specified. Users never call the matcher; the type checker
  builds the call from the `PatSyn` record. Note [Required foralls in Core]
  (`GHC/Core/TyCo/Rep.hs`): "the Core type just isn't able to express more than one
  visibility". So the matcher needs no flag cast. The desugarer of a pattern match is
  unchanged: the visible arguments are type arguments of the matcher call and of the
  continuation, as the invisible ones are today.
- **Builder.** `$bP` has the user-visible type of §4.3, with Required binders. Its body is a
  Core lambda, whose type has Specified binders, so the builder casts the flags. This is
  exactly the data constructor wrapper case (Note [Flag cast in data con wrappers],
  `GHC/Core/DataCon.hs`). Reuse that code.
- **Interface.** `IfacePatSyn` stores the binders with their `ForAllTyFlag`:
  `ifPatUnivBndrs, ifPatExBndrs :: [IfaceForAllSpecBndr]` (`GHC/Iface/Syntax.hs:269-270`)
  become `[IfaceForAllBndr]`. This is an interface format
  change, so the first build needs an unfrozen build.
- **Template Haskell.** `PrefixPatSyn [Name]` can already name a visible type argument. The
  pattern side has `TypeP` and the expression side `TypeE` (`GHC.Internal.TH.Syntax`). The
  reified pattern synonym type keeps the visible binders. No new TH constructors.

## 6. Interaction with DependentTypes and other extensions

- **`foreach` (retained) binders.** `pattern VC :: foreach (n :: Nat) -> a -> Vec a n -> Vec
  a (S n)` makes `n` a runtime argument whose value occurs in later types. The matcher
  continuation then has a retained dependent binder (`foreach n -> ...`, a `DepFunTy`), and
  the builder too. The fork already has the retained-field machinery for data constructors
  (constructor proofs `TermVarTy x ~# 'K ...`, the transport of later field types, Note
  [Nested retained constructor patterns]). This spec leaves `foreach` out of version 1:
  the visibility change above is erased-only. Version 2 should reuse the constructor
  machinery for the matcher continuation (Q4).
- **TypeAbstractions (#448).** `@a` and visible binders combine in signature order.
- **ScopedTypeVariables.** It "has no effect on variables introduced by `forall a ->`"
  (#281 Part I item 3); the LHS argument binds the variable explicitly.
- **ViewPatterns.** #281 Part II item 4: `p1 -> p2` in patterns conflicts with view patterns;
  this does not change. A visible type argument in a pattern synonym use is an ordinary
  argument pattern.
- **COMPLETE pragmas.** Unchanged: a COMPLETE set names pattern synonyms, not their types.
- **Name resolution and punning.** As #281's "Effect and Interactions": `P T` in a pattern or
  expression resolves `T` as a term first, then T2T. With `-XDependentTypes` (which implies
  `NoListTuplePuns` in the fork), `List a` must be used instead of `[a]`.
- **Record pattern synonyms, infix pattern synonyms.** Not allowed with visible binders in
  version 1 (Q5).

## 7. Open questions

- **Q1. Interleaving.** Resolved in section 3.1: late universals (determined
  injectively by the result), late existentials, and late provided contexts
  after value arrows are supported and serialized via `PatSynLateStep`.
  Invisible `@a` abstractions on the matcher declaration retain their leading
  universal scope.
- **Q2. Universal type patterns that refine.** A type pattern for a visible universal can
  only bind variables of the scrutinee type (`P (Maybe b) x` against `T (Maybe Int)`). Should
  `P Int x` against a polymorphic scrutinee `T a` be an error (rigid mismatch), or a
  refinement? Follow data constructors: it is an equality check, so `T a` against `Int` is
  a type error. Same as `MkU (type Int)` today.
- **Q3. Pattern synonyms without signatures.** Rejected when they would need a visible
  binder, as in #448 ("please just use a type signature").
- **Q4. `foreach` pattern synonyms.** Needs a separate design on top of the retained
  constructor machinery. It should come after a `foreach` data constructor works in every
  position that a pattern synonym needs (nested, as an argument of a view pattern).
- **Q5. Records and infix.** A record pattern synonym with a visible binder would need a
  field for the type argument, which has no selector. Recommendation: forbid, as #448 forbids
  infix `@`-binders.
- **Q6. Upstream compatibility.** #23704 is open and unspecified. Upstream may choose
  differently, for example require the `type` herald in the LHS. The fork's design keeps the
  #448 positions, so it is the most likely upstream choice. Risk: high.

## 8. Other languages

- **Agda.** Pattern synonyms are "implemented by substitution on the abstract syntax, so
  definitions are scope-checked but *not type-checked*"
  ([user manual, Pattern Synonyms](https://agda.readthedocs.io/en/latest/language/pattern-synonyms.html);
  local copy `agda/doc/user-manual/language/pattern-synonyms.lagda.rst`). A synonym is used
  on both sides ("on the left hand side (when pattern matching) as well as the right hand
  side (in expressions)"). Since Agda 2.4.0 a synonym "can now have implicit arguments"
  (`pattern tail=_ {x} xs = x ∷ xs`; release notes 2.4.0, issue #860). Types are terms in
  Agda, so an explicit argument of a synonym may be a type. The visibility of each synonym
  argument is chosen by the synonym, independently of the constructor. This supports the
  #378 independence rule for synonyms.
- **Lean 4.** No pattern synonyms. A definition with `@[match_pattern]` may appear in a
  pattern; "the application is unfolded, and the normal form of the resulting term is used
  as the pattern", and default arguments are inserted as usual
  ([reference, Pattern Matching](https://lean-lang.org/doc/reference/latest/Terms/Pattern-Matching/);
  [API, MatchPatternAttr](https://lean-lang.org/doc/api/Lean/Meta/Match/MatchPatternAttr.html)).
  Explicit and implicit arguments of such a definition follow its ordinary binders, so an
  explicit type argument is written at the pattern, as in this spec.
- **Idris 2.** No pattern synonyms. A PR proposed a `%pattern_synonym` directive: "Functions
  tagged with the `%pattern_synonym <name>` directive, are normalised on the LHS of pattern
  matching definitions" ([Idris2 PR #1646](https://github.com/idris-lang/Idris2/pull/1646));
  it was closed without merging in 2022. Views are the usual substitute. Not a source for
  this design.

Summary: the dependently typed languages either expand synonyms syntactically (Agda) or
unfold definitions (Lean). In both, an explicit type argument of a synonym is an ordinary
explicit argument, at patterns and in expressions. This matches §3.3.

## 9. Test plan

All tests use `-dcore-lint`; the run tests run at `-O0` and `-O1` and in GHCi.

should_compile:
1. `pattern P :: forall a -> a -> T a; pattern P a x = MkT a x`; uses `f (P Int x)`,
   `f (P t x) = (x :: t)`, `g x = P Int x`, `g' = P (type Int)`.
2. A visible existential: `pattern Ex :: forall a -> Show a => a -> Box`, match
   `Ex a v -> show (v :: a)`, build `Ex Bool True`.
3. Mixed visible and invisible binders with `@a` on the LHS
   (`pattern Q @a b p = ...`, `Q :: forall a. forall b -> ...`).
4. Explicitly bidirectional with a different builder equation.
5. A universal type pattern that binds a variable: `f (P (Maybe b) x) = (x :: Maybe b)` at
   `T (Maybe Int)`.
6. Import from another module (interface round trip), at `-O0` and `-O1`.
7. TH: reify the pattern synonym and splice a use with `TypeP` and `TypeE`.

should_fail:
8. Missing visible argument in a pattern and in an expression (arity error).
9. A visible binder after a term argument (version-1 restriction message).
10. No type signature, but the LHS has a type argument.
11. A visible existential that the RHS pattern does not bind.
12. Record and infix forms with visible binders.
13. `P Int x` against a scrutinee `T Bool` (type mismatch in the type pattern).

should_run:
14. Build with `P Int 3`, match with `P t x`, print; also across a module boundary.

Regression: the existing pattern synonym tests (`testsuite/tests/patsyn`) and the dependent
suite.

## 10. Size and plan

- Spec: this document. Implementation: L (parser none; renamer for LHS type arguments;
  `tcCheckPatSynDecl` split; pattern-use and expression-use checking; `PatSyn` and
  `IfacePatSyn`; builder flag cast; TH reify). Interface change: yes.
- Order of commits: (1) `PatSyn` and `IfacePatSyn` carry `TyVarBinder`s, no behaviour
  change; (2) declaration checking and the renamer; (3) pattern and expression uses;
  (4) TH; each with its tests.

# Termination modes in Core

A termination mode on a binder specifies what its caller must supply. An argument for a logical binder needs a logical typing derivation. A programmatic binder admits ordinary Haskell expressions. The body of a function has its own typing judgment. The design below targets a restricted implementation of Liu and Weirich’s System DE in lazy Haskell. [ICFP 2023](https://doi.org/10.1145/3607852) · [Mechanization](https://github.com/yiyunliu/LogicProgram/tree/ad37a65ffac3822040ea8a6094b86f16e62bf2c7/coq)

The [LogicalTypes proposal](specs/logical-equality.rst) describes the source language.

## Source contract

For `Bool %L -> Bool`, a caller can pass `True`, `False`, or a variable bound
by another logical Boolean arrow. The function can forward that variable:

```haskell
{-# LANGUAGE LogicalTypes #-}

truth :: Bool %L -> Bool
truth x = if x then True else False

forward :: Bool %L -> Bool
forward x = truth x
```

A client can import `truth` and write `truth False` with its ordinary language
settings. If `f` has the type `Bool -> Bool`, its definition `f x = truth x`
uses a programmatic binder as a logical argument. The type checker rejects
that call. The grade constrains the argument supplied at the call. A logical result,
equality reflection and proof erasure each need further typing rules.

A named, visible retained binder can use a finite logical constructor tree as an
index in its result. For example, `tag :: foreach (c %L :: Colour) -> Proxy c`
allows `tag Red :: Proxy Red`. For `data Nat = Zero | Succ Nat`, a binder
`tagNat :: foreach (n %L :: Nat) -> Proxy n` also accepts `tagNat (Succ Zero)`.
Passing `Succ n` requires a logical binding for its tail `n`. At each call the compiler checks the logical
argument before substituting it for `c`. A variable bound by an ordinary
`foreach (c :: Colour)` supplies no logical evidence.

A retained logical binder can use a closed parameterized domain such as `Maybe Bool`. At a call with `Just b`, the checker verifies the field at `Bool` before using the promoted constructor in the result. A programmatic `b` supplies no logical evidence.

A constructor alternative on a retained logical natural exposes a finite
predecessor. An ordinary recursive function can use it in a call that
requires a logical argument:

```haskell
plusZero :: foreach (n %L :: Nat) -> Plus n 'Zero :~: n
plusZero Zero = Refl
plusZero (Succ k) = case plusZero k of Refl -> Refl
```

Here `Plus 'Zero m = m` and `Plus ('Succ n) m = 'Succ (Plus n m)`.
The function inspects the natural and its induction hypothesis at runtime.
Its result has the ordinary Haskell equality type. [Example using ordinary addition](Showcase.hs)

Use `LogicalTypes` to write an explicit mode. The `foreach` example also uses `DependentTypes`.

```haskell
a %L -> b
foreach (n %L :: Nat) -> Vec a n
forall (n %L :: Nat). Vec a n
```

With `LogicalTypes` alone, omitting a mode selects the programmatic mode.
With `Logical`, written value arrows and named, annotated binders in a
leading visible `foreach` telescope can default to `%L`. The latter default
applies in complete top-level value signatures. Write `%P` to select the
programmatic mode.

Multiplicity, termination and matchability are independent. The notation `a %1 %L -> b` would require a logical argument and use it linearly. Similarly, combining `-XDependentTypes`, `-XLinearTypes` (`%1`), and `-XLogicalTypes` (`%L`) gates unchecked in-place `MutableArray` indexing on a logical bounds proof with zero runtime bounds checks. [Zero-bounds-check mutable array target example](specs/logical-equality.rst) The current checked ordinary logical arrow requires `Many`. Preserve the existing meaning of a required erased binder, an invisible retained binder, and an ordinary lazy application. Print an explicit `%L` where needed for the user to recover the type.

The checked ordinary source form supports `A %L -> R`. The argument must be a closed, lifted structural type. It can be applied, such as `Maybe Bool`. The result can be any type with no quantifier or constraint. It can mention type variables, and it can be a function type with a linear or logical argument. A `Logical` module also requires a closed structural result. Outside a `Logical` module the argument can also be an indexed proof type, such as `Lt k n`. Its value is a finite tree of constructors whose fields are again proofs. The caller's proof must have exactly the instantiated argument type, without an equality from the context. A function of type `Bool %L -> Maybe Bool` can return `Just` with a partial field. Checking the argument supplies no logical evidence for the result. This arrow uses multiplicity `Many` and matchability `U`.

A logical parameter binds a variable. Parentheses on that variable are
permitted. The 944 candidate also admits a bang. An explicit bang or a bang
from `Strict` has the usual demand on the argument. An explicit lazy pattern
is outside this form.

A caller can supply a saturated constructor or a variable bound by a logical arrow at the expected type. In the 9925 candidate, the checker uses the expected type to instantiate constructors of closed applied types. Each constructor field must meet the same rule, including fields that Haskell evaluates lazily. For `data Flags = Flags Bool Bool`, the checker accepts `Flags True False`. It rejects `Flags True x` if `x` has an ordinary programmatic binding. This check is static and leaves field evaluation unchanged.

A logical value argument can share a checked value with a nonrecursive
`let` in the 9925 candidate. For example, `let x = Succ n; y = x in Succ y` checks if `n` has
a logical binding. Each simple binding must have a constructor or lexical
variable at the head of its right-hand side. Every right-hand side must
check, including an unused one. This rule also applies under `Strict`.

A caller can fully apply a lambda with variable patterns inside an
ordinary logical argument. In `(\x b -> if b then x else Succ x) n flag`,
the checker verifies `n` and `flag` in the outer scope. It then checks the
body under `x` and `b`. This checks every argument, including an unused
one, and every field of the result, including lazy fields. It preserves
the original application and its demand. A call to a named function
does not supply a logical result in this fragment.

The body can return any ordinary Haskell expression of type `R`. A call result is programmatic even when the argument is logical. It can contain a partial field. Observing the outer constructor does not force its lazy fields.

A caller can also supply `if b then Red else Green` when `b` is logical
and both alternatives have logical values. The checker verifies each
alternative even when the condition is a constant. A conditional that
uses a user-defined `ifThenElse` requires a separate derivation for that
function call.

A caller can also use an exhaustive case on a logical variable with a
closed structural type. In an ordinary value argument, the scrutinee can
also be a saturated constructor application or an ordinary conditional
with a closed type determined by its operands. For example, `case Just True of
{ Nothing -> False; Just b -> b }` supplies a logical `Bool`. The field `b`
has the type given by `Maybe Bool`.

Write each constructor pattern once. Each pattern can bind a field or use
a wildcard for it. In an ordinary value argument, an unguarded final `_`
can cover the remaining constructors.
For example, if `n` is logical:

```haskell
case n of
  Zero -> Zero
  Succ k -> k
```

The whole scrutinee must be finite. This supplies a logical premise for
each bound field in its alternative. The checker verifies every alternative.
This rule does not force any field at runtime. It does not admit lazy or
nested field patterns, guards, or `where` declarations in the alternatives.

A complete function signature can specify an erased logical argument in its
outer telescope. The binder must be named and have a closed monomorphic
lifted structural kind. For example:

```haskell
{-# LANGUAGE DataKinds, DependentTypes, ScopedTypeVariables, TypeApplications #-}

import Data.Proxy (Proxy(..))
import GHC.TerminationMode (L)

data Nat = Zero | Succ Nat

checked :: forall (n %L :: Nat). Proxy n
checked = Proxy

forward :: forall (n %L :: Nat). Proxy ('Succ n)
forward = checked @('Succ n)

one :: Proxy ('Succ 'Zero)
one = checked @('Succ 'Zero)
```

Supply the argument with a written `@` to a directly named function. A
caller can use a local or imported function. For an imported function, the
checker reads the binder mode and kind from its interface. A written
argument can use a saturated promoted constructor or the exact lexical
variable bound by a logical forall. The structural kind can have closed
type parameters. For example, at `Maybe Bool`, `'Just b` checks if `b`
is a logical variable of kind `Bool`. The promoted constructor's inferred
type parameters must agree with the domain. Each field must satisfy the
same rule at its instantiated kind. The checker rejects programmatic variables,
wildcard arguments, implicit instantiation, and type families.

A complete function signature with no outer type parameters can put one
erased logical binder after one plain arrow in the 9925 candidate or a
longer prefix of plain arrows in the 944 candidate. Each input must
have a monomorphic type. At the call, provide the positional value
arguments before the logical type argument.

```haskell
checkedAfter :: Bool -> Char -> (forall (n %L :: Nat). (Proxy n, (Bool, Char)))
checkedAfter value tag = (Proxy, (value, tag))

example :: (Proxy ('Succ 'Zero), (Bool, Char))
example = (checkedAfter True 'x') @('Succ 'Zero)
```

The value arguments supply no logical evidence. The checker matches
each input and the resulting function type against the named function's
signature. Parentheses are permitted. Runtime wrappers, implicit evidence
arguments, retained arguments, and Quick Look instantiation are outside
this form. Template Haskell formation and deferred checking remain disabled.

## Typing and evidence

With `LogicalTypes`, `GHC.TerminationMode.reflectEq (Refl :: A :~: B) body` checks a literal `Refl` with a complete type signature. The checker uses existing nominal conversion or an exact primitive nominal coercion already bound in the outer context. It checks the proof before it adds the equality to the body’s context. The inner context is empty. The witness may compose checked proofs with `Data.Type.Equality.sym`, `trans`, and `apply`. Each operand checks in the outer context. Transitivity requires nominal evidence connecting the middle endpoints. For `apply`, the first proof relates two matchable type functions and the second proof relates arguments of their domain kind. The compiler constructs their nominal application coercion. The resulting cast uses ordinary Core coercions and emits no proof expression. The checked form requires the ordinary compilation stage and immediate type errors.

Within the witness, a nonrecursive let can name a checked equality and reuse it in `sym`, `trans` or `apply`. Each binding must have a simple right-hand side that checks even if the body does not use it. A recursive binding or a boxed proof variable fails this check.

A match on a GADT can bind a primitive coercion for its branch. The enclosing match still evaluates its scrutinee. A boxed equality dictionary, a representational equality, and an abstract `:~:` operand cannot supply this premise. A new induction theorem at a neutral index still needs a checked derivation.

The standalone native producer checks a complete transport definition at an
erased logical index. The module supplies a retained proof on a closed unary
natural type. Its base must return the actual `Refl` constructor. Its step
must inspect the same proof at the lexical predecessor. The backend checks
nominal reductions for the common finite base and the two successor cases.
The resulting interface is opaque. The native object returns the original
payload. A separately compiled client can use the transport at an abstract
logical index. The other producer mode reads a signature-only Haskell file.
[Standalone source example](examples/native-nat-transport/README.md)

A literal `Refl :: n :~: n` can mention a retained programmatic natural.
Reflexivity uses the lexical identity of `n` and leaves its value unevaluated.
A fresh programmatic index with the same type supplies no equality with `n`.

A logical term can be used programmatically at the same type. This subsumption rule has a direction. An FC coercion is symmetric, so binder congruence must require the same termination mode at both ends at every role. Distinguish the termination mode of a binder from its relevance at runtime and its visibility in source. Resurrecting a context for an erased argument makes its variables relevant and preserves their termination modes. [Typing and resurrection](https://github.com/yiyunliu/LogicProgram/blob/ad37a65ffac3822040ea8a6094b86f16e62bf2c7/coq/lp.ott#L687) · [Subsumption](https://github.com/yiyunliu/LogicProgram/blob/ad37a65ffac3822040ea8a6094b86f16e62bf2c7/coq/subsumption.v#L47)

Reflection takes a logical equality witness at mode θ₀ from the outer context. Check θ₀ ≤ θ and type both endpoints at the same type in the outer context at θ. A congruence may extend the inner context. It may not use those additional variables to construct the witness or type the endpoints. Both contexts together must be well formed. [E-Reflect](https://github.com/yiyunliu/LogicProgram/blob/ad37a65ffac3822040ea8a6094b86f16e62bf2c7/coq/lp.ott#L553)

Irrelevant application congruence requires equality of the heads, typing derivations for each argument in the resurrected combined context and typing derivations for both applications. It also requires an equality between the instantiated result types, checked with an empty inner context. The rule casts the left application with that evidence. An initial implementation can require identical instantiated result types and use reflexivity. It must still establish computational irrelevance for the binder. [E-AppCongIrrel](https://github.com/yiyunliu/LogicProgram/blob/ad37a65ffac3822040ea8a6094b86f16e62bf2c7/coq/lp.ott#L629)

## Logical data in a lazy implementation

System DE proves weak normalization of closed logical terms. Its natural successor takes an argument at the same mode as the result. A successor covalue must have an appropriate value in its field. The primitive natural number induction rule checks its motive, scrutinee, base and step logically. The sort can inhabit itself only in the programmatic fragment. Certain logical functions can take a programmatic type argument when the codomain meets the logical type restrictions. [Naturals and induction](https://github.com/yiyunliu/LogicProgram/blob/ad37a65ffac3822040ea8a6094b86f16e62bf2c7/coq/lp.ott#L713) · [Logical types](https://github.com/yiyunliu/LogicProgram/blob/ad37a65ffac3822040ea8a6094b86f16e62bf2c7/coq/LTy.v)

A Haskell case expression can observe the head of a constructor while its fields remain suspended. Start by admitting closed finite logical data and variables with a logical derivation. Track the fields required by the interpretation of each constructor. This check is static. Ordinary Haskell data must retain its lazy behavior. Strict fields force only weak head normal form.

The initial logical fragment accepts finite constructor trees and locally bound logical arguments. An open family application, a stuck or diverging closed family application, or a source equation admitted by a termination assumption supplies no derivation under these rules. Explicit erased logical arguments use this check before substitution. Keep the distinctions in the elaborator, interface reader and optional Core Lint.

For general positive datatypes, define the interpretation of admissible values. Prove the constructor, recursor, substitution and conversion cases. For recursive source definitions and closed type families, check coverage over the reachable pattern vectors and justify termination across the recursive group. A totality verdict can select candidates to check. A checked logical derivation must survive substitution, separate compilation and optimization.

Logical consistency means that no closed logical term inhabits `Void`.
The logical fragment requires mode separation, unconditional termination, strict
positivity, and guarded recursive `newtype` declarations. Logical sorts also
require universe stratification. An impredicative `Type :: Type` admits Hurkens'
paradox even with strict positivity and without general recursion.

GHC applies Variant A's inferred `L0` and `L1` checks at supported logical
positions under `-XLogicalTypes`. It checks ordinary imported types on demand
when they enter those positions. Ordinary Haskell retains `Type :: Type`.
Establishing consistency for the full fragment requires a normalization and
canonical-forms argument for the terms GHC accepts. [Logical soundness obligations](specs/logical-equality.rst)

The external formalization in Dependent Haskell proves weak-head normalization
and uninhabitedness of `DVoid` for closed logical terms in its System DE calculus.
It proves termination under call-by-need for erasures of those terms in its
runtime calculus. The correspondence from GHC's source checks and Core evidence
through optimization to native execution remains open. [Weak-head normalization and consistency](https://github.com/TharkunAB/dependent-haskell-core/blob/52dbf5818eca62d1f0bca7bc55c4ff3b47fa5af4/src/DHCore/Dep/SystemDE/Soundness.hs#L259-L285) · [Call-by-need termination](https://github.com/TharkunAB/dependent-haskell-core/blob/52dbf5818eca62d1f0bca7bc55c4ff3b47fa5af4/src/DHCore/Dep/SystemDE/Soundness.hs#L1676-L1706)

## Correspondence with the paper

The paper writes `Γ₀` for the inner congruence context, denoted `Δ` here. A rule below is supported only for the listed checked operation. The paper's proofs concern its own calculus. The GHC tests exercise particular elaborations and runtime observations. [Paper §§3–4, Figures 3, 4 and 6 on pp. 10, 12 and 16](https://doi.org/10.1145/3607852)

The public handoff at `a2797ed080` records compiler `5e7746a7d4`. It includes checked logical arguments, retained structural proofs and the standalone erased-index producer. For that revision, build the provider with `NatTransportFromSource --definition`. Compile clients with the ordinary GHC driver. [Verified compiler and checks](https://github.com/TharkunAB/dependent-ghc/blob/a2797ed080ad7f4a44eabda043a8538035fbf1f8/HANDOFF.md#L176-L183)

The later driver supports source modules that select `-fchecked-native-nat-transport`. Its induction fragment includes a right unit, the successor law and associativity of binary Peano addition. A list proof can recurse on the tail and preserve each head. The module can export either an opaque payload transport or an ordinary boxed equality. Importing the boxed equality gives the client the usual `Refl` match. [Driver modes and examples](examples/native-nat-transport/README.md) · [Boxed list proof](../../testsuite/tests/ghc-api/nat_induction/NatNativeBoxedList.hs) · [Successor proof](../../testsuite/tests/ghc-api/nat_induction/NatNativeSuccRight.hs)

| Paper rule | Published check | Candidate work and remaining premise |
| --- | --- | --- |
| Fig. 3 `T-TYPE` | GHC keeps `Type :: Type` unchanged outside `-XLogicalTypes` (`Type` is a synonym for `TYPE LiftedRep`, so `Proxy (Type :: Type)` still checks in `%P`). At supported logical positions, Variant A checks predicativity at `L0` and `L1` and checks ordinary imported types on demand. [Type and kind test](../../testsuite/tests/dependent/roadmap/RoadmapUnifyTypesAndKinds.hs) | The paper admits the self-typed sort at P only. Its logical type judgment (Fig. 10) separates logical and programmatic sorts. Relating arbitrary Haskell types to that judgment requires a general mode-indexed kind judgment. Scoped explicit `Type 0`/`Type 1`/`forall l` remains an optional later extension under `-XLogicalTypes`. |
| Fig. 3 `T-Empty`, `T-ConsTm`, `T-Var` | Renaming and typechecking establish actual lexical binders. Logical variables can flow to either ordinary or logical calls. A programmatic variable cannot supply the finite logical operand. [Ordinary and retained arguments](../../testsuite/tests/dependent/should_run/SystemDELogicalBoolProvider.hs) · [Retained controls](../../testsuite/tests/dependent/should_run/LogicalRetainedEnum.sh) | The checker tracks lexical evidence for specific binders. A general context-formation and variable judgment must account for relevance, mode, dependency and scope under every new binder. |
| Fig. 3 `CT-Leq`, `CT-Top` and Lemmas 3.3–3.4 | GHC distinguishes logical and programmatic operands from runtime and erased binders. Erased logical Nat indices can appear in types. `SystemDEErasedLogical` rejects ordinary variables, wildcards and omission. [Erased controls](../../testsuite/tests/dependent/should_run/SystemDEErasedLogical.sh) | The paper checks irrelevant uses in the resurrected context, changing relevance while preserving termination modes. GHC's selected source paths do not establish this judgment for arbitrary term dependencies. Visibility, multiplicity and matchability remain separate. |
| Fig. 3 `T-Pi` | Source can form a restricted ordinary logical arrow, a visible retained `foreach`, or a specified erased logical `forall` over a supported domain. Interface tests inspect the binder and reject a programmatic operand. [Erased binder controls](../../testsuite/tests/dependent/should_run/SystemDEErasedLogical.sh) | 9925 accepts closed applied ordinary argument types such as `Maybe Bool`. Its result restriction stays monomorphic. General `T-Pi` needs well-formed domains at the binder's mode and codomains in the extended context, including dependent and higher-order logical types. |
| Fig. 3 `T-Abs`, `T-App` | Checking `%L` authenticates the argument before substitution. The abstraction and its result remain ordinary Haskell. `SystemDELogicalTidyResult` distinguishes observing a result from demanding its partial branch. [Runtime result test](../../testsuite/tests/dependent/should_run/SystemDELogicalTidyResult.hs) | The direct-lambda check establishes a finite result from a finite operand at each binder and a checked body. It covers fully applied variable lambdas over closed structural argument types. A general rule still needs a logical judgment for named functions, partial applications, and dependent or higher-order results. [Direct-lambda source and Core controls](../../testsuite/tests/dependent/should_run/SystemDELogicalStructuralCase.sh) |
| Fig. 3 `T-Eq`, `T-Conv`, `T-Reify` | GHC has homogeneous `(:~:)`, nominal family conversion and ordinary Core casts. A `Refl` match can bind primitive nominal evidence. A literal `Refl` inhabits a checked equality type. [Nominal witness example](../../testsuite/tests/dependent/should_run/SystemDECheckedReflectProvider.hs) | Ordinary boxed equality can be partial. GHC has no general source `reify` for a checked System DE coercion. A general `T-Eq` must check both endpoints at the mode annotated on the equality. `T-Conv` and `T-Reify` need checked evidence with empty `Δ`. |
| Fig. 4 `E-Reflect` | `reflectEq` accepts ascribed literal `Refl`, `sym` and `trans`. Endpoint evidence comes from nominal conversion or an exact enclosing primitive nominal CoVar. The check precedes the new Given. The outer GADT match still demands the boxed witness. [Evidence and demand tests](../../testsuite/tests/dependent/should_run/SystemDECheckedReflectEq.sh) | The source rule uses empty `Γ₀`. The scoped checker can reuse exact retained logical Ids in endpoints. Arbitrary logical proof calls and general induction still require a checked typing derivation in `Γ`, the bound `θ₀ ≤ θ`, and both endpoints at the same type at `θ` in `Γ`. A signature or a totality flag cannot substitute for that derivation. |
| Fig. 4 `E-PiCong`, `E-AbsCong` | Core checks dependent function coercion structure and agreement of binder modes. `ForAllBinderMode` exercises substitution and lint at quantified binders. [Core Lint](../../compiler/GHC/Core/Lint.hs) · [Binder API test](../../testsuite/tests/ghc-api/ForAllBinderMode.hs) | These Core checks supply no general abstraction congruence judgment. A new rule must keep `Δ` distinct from `Γ`, extend only `Δ` under congruence and transport the dependent codomain at a changed binder domain. Mode subsumption does not license a symmetric coercion between different modes. |
| Fig. 4 `E-AppCong` | GHC already implements ordinary nominal Core application congruence. | 944 adds `Data.Type.Equality.apply` for checked nominal head and argument proofs at a matchable function kind. Its tests reject boxed operands and unmatchable heads. The general rule also needs typed dependent result applications and the explicit result-type coercion in the resurrected combined context with empty `Δ`. [Application controls](../../testsuite/tests/dependent/should_run/SystemDECheckedReflectEq.sh) |
| Fig. 4 `E-AppCongIrrel` | GHC can erase an argument and still distinguish its type indices. `ProofIrrelProv` relates primitive coercion evidence under its own premises. [Core coercion representation](../../compiler/GHC/Core/TyCo/Rep.hs) | Check two applications with distinct rigid proof indices even when STG drops both arguments. To equate them, the rule needs computational irrelevance at that slot, typed arguments in the resurrected context, typed applications, and equality of the instantiated result types. |
| Fig. 6 `T-Nat`, `T-Zero`, `T-Succ` | Closed constructor trees and lexical logical predecessors supply finite operands. The checker inspects every field, including suspended fields, and checks exhaustiveness when it admits a case. [Source case controls](../../testsuite/tests/dependent/should_run/SystemDELogicalStructuralCase.sh) · [Core operand checks](../../testsuite/tests/ghc-api/FiniteLogicalArgument.hs) | 9925 extends the constructor check to closed applied types at ordinary arrows. A general logical data interpretation must justify fields, constructor and case rules, and termination for all admitted scrutinees under lazy evaluation. An outer constructor in weak head normal form is insufficient. |
| Fig. 6 `T-Ind` and App. A.3.1 `R-Ind`, `R-IndZero`, `R-IndSucc` | The retained `plusZeroLogical` inspects its natural and its predecessor at runtime. The standalone producer can check the same source induction for transport at an erased index. It checks the source equations and independently checks the family reductions before native emission. The ordinary client gets a typed symbol in a normal interface. [Retained proof](Showcase.hs) · [Erased transport](examples/native-nat-transport/README.md) | The driver can check a bounded motive over a binary Peano family with fixed logical parameters. It checks the nominal reductions at zero and successor and compares both recursive endpoints. A separate list rule checks the tail and every preserved field. For a branching datatype, [Core Lint](../../compiler/GHC/Core/Lint/Induction.hs) checks a nominal branch proof with a separate hypothesis for each immediate recursive field. A checked earlier theorem can be used at finite operands, as in [mirror size preservation](../../testsuite/tests/ghc-api/nat_induction/TreeMirrorSize.hs). The current native result has one erased index at a closed structural kind. General induction still needs a logical judgment for the motive and scrutinee, a scoped induction hypothesis, and preservation under substitution and reduction. [Fixed parameters](../../testsuite/tests/ghc-api/nat_induction/NatNativeBoxedAssoc.hs) · [Nominal premise checks](../../testsuite/tests/ghc-api/nat_induction/NativeNatTransportEntry.hs) |
| §4.1 substitution and preservation and §3.4 erasure | Core substitution, Tidy, interface readback and lint preserve tested modes. Native tests erase ordinary coercions and erased arguments while retaining demand for the enclosing proof match. [Erased API test](../../testsuite/tests/ghc-api/ErasedLogicalTypeApp.hs) · [Demand test](../../testsuite/tests/dependent/should_run/SystemDECheckedReflectEq.hs) | The paper's Lemmas 4.2–4.4 and 3.8–3.9 cover its substitution, reductions, and erased calculus. Theorem 4.22 and Lemma 4.18 depend on its logical relation. GHC still needs a correspondence that preserves scope and mode through optimization and relates erasure to call-by-need heaps, sharing, `seq`, and exceptions. The correspondence remains open. |

## Implementation and verification order

1. Preserve grades in binder construction, substitution, coercion endpoints, type equality and ordering, type-map keys, interfaces, and printers. Keep existing interface payload tags for programmatic binders. Coordinate the interface version before emitting new tags. Measure the effect on ordinary modules.
2. Check annotated binders and arguments during elaboration. Repeat the checks in Core Lint. Include source tests with lint disabled and separate provider and client builds with lint enabled. Check static rejection of other arguments in the restricted fragment.
3. Add evidence forms only with the rule premises above. Check evidence types during production and interface loading. A source `forall` alone cannot justify irrelevant application congruence. Record which forms of equality, types, and terms the checker admits.
4. Qualify runtime proof erasure separately. The artifact gives a forward simulation to its own erased calculus. A Haskell implementation must relate this to call-by-need heaps, case analysis, sharing, and `seq`. Test observable behavior at different optimization levels and across an interface. [Erasure theorem](https://github.com/yiyunliu/LogicProgram/blob/ad37a65ffac3822040ea8a6094b86f16e62bf2c7/coq/simulation.v#L234) · [Heap evaluation](https://doi.org/10.1145/158511.158618)

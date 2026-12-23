Logical equality for Haskell
============================

.. highlight:: haskell
.. header:: Local proposal draft for the experimental dependent Haskell compiler.
.. sectnum::
.. contents::

Introduce ``-XLogicalTypes``. A library can require a *logical* argument,
one for which the caller supplies a logical typing derivation. For a
structural value such as a natural or tree, the derivation establishes
finiteness.
An explicit operation, ``reflectEq``, lets a checked proof justify a nominal
equality in the type of an expression. A client can use the library through
its normal interface. The full target combines `Liu and Weirich's System DE`_
with a checked Haskell surface fragment. The proposed ``-XLogical`` extension
makes totality an obligation for logical declarations in an opt-in module.
The GHC prototype supports selected logical arguments, results, and proofs.

Motivation
----------

Consider a library that exports ``mirror :: Tree a -> Tree a`` and
``size :: Tree a -> Nat``. A client has a value indexed by
``size (mirror t)`` and needs one indexed by ``size t``. The programmer
can prove these indices equal by induction. At an abstract ``t``, reducing
the two expressions gets stuck. If ``t`` is erased, running the induction
to produce an equality witness would require a tree the caller does not have.

Haskell already has an equality witness and an eliminator::

    use :: (a :~: b) -> a -> b
    use Refl x = x

This definition evaluates the witness. That evaluation is observable even
when the endpoints coincide. Evaluating ``use undefined True :: Bool`` raises
an exception.
The proposed operation gives the programmer a way to ask for a different
evaluation behavior, at a site where GHC can justify it.

Proposed Change Specification
-----------------------------

Target calculus
~~~~~~~~~~~~~~~

The formal specification of the target is System DE, Figures 1–6 and
Appendices A–B of the paper. For each well-typed term in that calculus,
the objective is a type- and mode-preserving representation in GHC and
execution consistent with the paper's erasure. Compiler constructs admitted
in this logical fragment must in turn have a checked derivation or a
separately justified extension to the calculus. Haskell has additional
observations, including exceptions, ``seq``, and sharing. The GHC
correspondence must state its scope for these observations.

The following obligations define the full target.

* **Contexts and modes (Figs. 1–3).** Track relevance (relevant or
  irrelevant) independently of termination (logical or programmatic).
  A logical term can be used programmatically. A programmatic derivation
  alone does not justify logical use. Check context formation, weakening,
  narrowing, context adjustment for irrelevant uses, and substitution at the
  declared mode. The paper admits its self-typed sort at programmatic mode.
  GHC's ``Type :: Type`` cannot establish a logical universe. The paper
  obtains nontermination through its programmatic self-typed sort. GHC
  also admits ordinary general recursion; its interaction with logical
  evaluation requires a separate argument.
* **Terms and types (Fig. 3).** Give mode-indexed judgments for variables,
  dependent function formation, abstraction and application, equality
  types, cast, and reification. An equality records the mode of its
  endpoints independently of the mode of its witness. A function body has
  its own judgment. Conversion and reification require evidence checked
  with an empty inner congruence context. Conversion uses explicit
  evidence. The target decision procedure checks this explicit representation;
  inferring types for arbitrary Haskell programs is a different problem.
* **Equality (Fig. 4 and Appendix A.2.4).** Check a coercion at a mode and
  at its actual endpoints. Track the outer context and the inner context
  introduced while proving congruence under binders. Reflection checks the
  logical witness in the outer context alone. The target includes
  reflexivity, symmetry, transitivity, reduction evidence, congruence for
  casts, equality, reification, function types, lambdas and applications,
  function-type projections, and congruence for successors and induction.
  Relevant application needs equality of the operands. Irrelevant
  application still needs the typing premises and agreement of the
  instantiated result types.
* **Induction (Fig. 6).** Implement the natural-number eliminator at a
  dependent motive. Check the motive, scrutinee, base, and successor arm
  in the logical fragment. Give the successor arm a relevant logical
  induction hypothesis. The result can be used at either termination
  mode. Check the zero and successor computation rules
  and the conversions needed when the motive depends on the scrutinee. The target includes computations
  that return data as well as equality proofs. User-defined trees with two
  recursive children are a GHC generalization of the paper's natural
  numbers. Passing the tree example does not complete the eliminator.
* **Execution and metatheory (Fig. 5, §§3.4–4, Appendices A–B).** Account
  for computational reductions and administrative coercion reductions,
  including casts at function boundaries. Establish substitution,
  preservation, consistency of equality, weak normalization of closed
  logical terms, and progress for closed well-typed terms. An administrative
  step must preserve erasure; a computational step must be simulated in
  the erased language (Lemmas 3.8–3.9). Coercions, reified evidence, and
  irrelevant arguments need their specified erasures. The proof of equality
  joinability uses mode-aware parallel reduction (§4.2 and Appendix C);
  GHC need not evaluate programs with that relation. The `authors'
  mechanization`_ establishes results about System DE.

  A separate formalization written in Dependent Haskell proves properties of
  its own System DE calculus. The `induction motive lemmas`_ derive equal
  instances of the same well-typed ``L0`` motive from equal, well-typed logical
  scrutinees of natural-number or binary-tree type. Erasing a closed logical
  term in that calculus gives a term that
  `terminates under the modeled call-by-need semantics`_.
  A separate `adequacy theorem`_ shows that call-by-name and call-by-need
  evaluation on the model's erased runtime terms agree on termination and
  yield matching observable heads.

  The full target requires an external formalization in Dependent Haskell
  that relates GHC's checked fragment to its model, including motive
  checking, logical normalization, and call-by-need erasure. The metatheory
  must be sufficiently stratified to interpret the object universes and
  justify those results. A logical relation or equivalent adequacy theorem
  must account for observations of lazy inductive fields and for repeated
  application of logical function results. State the metatheoretic
  assumptions independently of the consistency of the fragment it models.

  The correspondence from GHC's source checks and Core evidence through
  optimization to native execution remains open. The tests in this
  repository check concrete elaborations and runtime observations.

Logical soundness obligations
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Type safety and erasure simulation do not by themselves establish logical
consistency (that ``Void`` has no closed inhabitant in the logical fragment).
Bridging that gap requires four conditions together:

1. **Termination modality and mode separation.** Ban general recursion,
   partial matches (``patError``), exceptions, ``IO``, ``unsafeCoerce``,
   ``TERMINATING`` assertions, and ``TRUSTED`` assumptions from the logical
   fragment (``%L``). Admit only structural or well-founded recursion verified
   unconditionally. Prove mode separation so programmatic (``%P``) terms cannot
   enter logical positions, including erased arguments and equality witnesses.
2. **Strict positivity and guarded recursive newtypes.** Require every
   logical datatype to be strictly positive (a non-strictly-positive type such
   as ``data Bad = Bad (Bad -> Void)`` inhabits ``Void`` without general
   recursion), reject unguarded recursive ``newtype`` declarations in ``%L``,
   and reject ``TRUSTED`` datatypes in ``%L``.
3. **Universe stratification (Variant A under ``-XLogicalTypes``).** GHC keeps
   ``Type :: Type`` unchanged outside ``-XLogicalTypes``: ordinary Haskell and
   ``-XDependentTypes`` alone have no universe-level parameters and no syntax
   changes. Even without general recursion and with strict positivity, an
   impredicative self-typed universe admits Hurkens' paradox and produces a
   closed logical inhabitant of ``Void``. At the logical positions it
   currently supports under ``-XLogicalTypes``, GHC applies Variant A's
   inferred predicative universe checks. Require satisfiable level constraints
   throughout the full logical judgment. In particular, reject cycles of
   strict inequalities such as ``l < l``.

   * **Option A (``T-TYPE`` / ``LTy``) with inferred predicative levels.**
     Small strictly positive predicative datatypes (such as ``Bool``, ``Nat``,
     ``Maybe``, ``Tree``, and ``Vec``) receive level ``L0``. Rank-1 and
     type-classifying signatures (such as ``forall (a :: Type). a -> a`` or
     ``p :: Nat -> Type``) live at ``L1``. The checker rejects ``Type :: Type``
     self-typing in ``%L``, impredicative datatype constructors (existential or
     higher-rank ``forall (a :: Type)`` inside a ``Type``-kinded ``data``
     declaration), and impredicative instantiation of ``L0`` parameters with
     ``L1`` types.
   * **On-demand level-checking of ordinary imports.** Declarations imported
     from ordinary (non-``-XLogicalTypes``) modules such as ``base`` and
     ``dependent-base`` remain usable without edits. When an imported type or
     binding crosses into ``%L``, GHC checks its strict positivity, absence of
     ``TRUSTED``/``TERMINATING`` assumptions, and predicative level on demand,
     failing closed if the declaration uses ``Type :: Type`` impredicativity or
     non-positive recursion.
   * **Orthogonality with ``-XSizedTypes``.** Sized-type termination indices
     (``Size``) remain orthogonal to universe levels.

4. **Normalization to consistency.** Once the logical fragment enforces
   conditions (1)–(3), prove normalization (for example, Normalization by
   Evaluation or a semantic logical-relations model) for a calculus that
   covers GHC's accepted logical fragment. Use progress and canonical forms to
   derive uninhabitedness of ``Void`` and show that GHC's checks enforce the
   premises. The external formalization proves `weak-head normalization`_
   and `uninhabitedness of empty datatypes`_ in its standalone predicative
   fragment. Both results require closed expressions with a
   ``LogicalHasType`` derivation and a ``LogicalWfSig`` signature.

Totality checking
~~~~~~~~~~~~~~~~~

**Target decision procedure.** Give the admitted source syntax and its
declarative typing rules independently of the implementation. A logical
typing judgment admits logical variables, saturated constructors with
logical fields, lambda and application checked at their modes, exhaustive
case analysis, and let bindings with checked definitions. Recursive groups
must use a structural decrease specified by the rules, or supply checked
size or well-founded decrease evidence at each recursive call. Specify
where source must supply types, elimination motives, and evidence for
induction and conversion. For sufficiently annotated source in this
fragment, elaboration and verification must terminate, accept only
derivable terms, and accept every derivable term. The explicit Core checker
must also be sound, terminating, and complete for its declarative rules.

The programmer supplies the proof. Proof search and recognition of every
terminating Haskell program are outside this contract. Conversion can use
reductions on checked logical definitions and explicit coercions. Arbitrary programmatic subterms,
including closed ones, stay opaque to logical conversion unless a rule
supplies checked evidence for a specific equality. The paper allows
reflexivity at programmatic endpoints, so a logical proof can state that a
loop equals itself without evaluating it.

**Meaning of totality.** Close a logical function's open context with a
substitution that satisfies its assumptions. The function must then yield a
logical result on every logical input. A higher-order result has the same
obligation at its function type. An inductive result normalizes to a finite
constructor structure with logical payloads, including its lazy fields.
Weak head normal form exposes only the outer constructor or lambda. Logical
typing retains Haskell's demand behavior. Erasure has separate evidence and
relevance rules. If the fragment later admits codata, require a separate
productivity judgment that ensures termination of each finite observation.
That judgment cannot serve as the finiteness premise for induction.

**Current use.** GHC's existing `totality checker`_ examines pattern
coverage, desugared Core, and size change across recursive calls. A total
function maps finite total inputs to a total result under its declared
assumptions. For a branching induction proof that uses auxiliary lemmas,
the native producer asks this checker to verify the retained proof and
its helpers. It accepts a built-in, unconditional verdict. For example,
replacing ``plusZero Z = Refl`` with ``plusZero Z = undefined`` prevents
the producer from emitting the theorem. A ``TERMINATING`` assertion,
plugin verdict, unknown result, or declared signature cannot supply this
premise. A library can use ``-ddump-totality`` to inspect the verdicts,
``{-# TOTAL f #-}`` to require verification of a binding, and
``-fwrite-totality`` to publish the verdict and its provenance in its
interface. A verdict accepted by the general ``TOTAL`` checker can have
different provenance from the stricter built-in evidence required here.
The separate branch checker proves the equality and verifies
that operands such as ``size l`` are finite. Termination of a function
alone says nothing about which two indices are equal.

**Certified named results.** A named logical computation must carry evidence
for its result. Consider these functions with the same argument contract::

    copy :: Bool %L -> Maybe Bool
    copy b = Just b

    partial :: Bool %L -> Maybe Bool
    partial b = if b then Just undefined else Nothing

Both definitions are ordinary Haskell functions. GHC certifies ``copy`` by
checking its constructor and field under the logical premise for ``b``.
The binder contract permits ``partial`` as a programmatic definition.
A logical result claim for it fails because ``Just undefined`` has a
partial field. A client with a verified logical ``b`` can use ``copy b``
where a logical ``Maybe Bool`` is required. GHC publishes this
certification in the interface. The `separate compilation test`_ checks
that changing the body invalidates the certification even when the type
stays the same. The `recursive logical result test`_ exercises a
body-only change at ``-O0`` and ``-O2``.

**Returning evidence to the checker.** A checked logical derivation can
support a positive totality result under its recorded input assumptions.
Reflection is checked during typechecking, while the existing totality
analysis normally inspects desugared Core later. Producers must publish
checked evidence, or check a candidate body in a separate phase, before
consumers can rely on it. The implementation must match the recorded input
assumptions and result obligation to the requested claim. The totality
checker can supply termination premises. The logical checker still checks
typing, scope, finite operands, and the exact equality.

Source syntax and scope
~~~~~~~~~~~~~~~~~~~~~~~

1. ``LogicalTypes`` implies ``Modifiers``. It is independent of
   ``DependentTypes``, ``LinearTypes``, and ``UnsaturatedTypeFamilies``.
   Existing requirements on ``forall``, ``foreach``, type applications, and
   the syntax of a type continue to apply.
2. An arrow or supported binder has one termination mode. The default is
   programmatic. Write ``%P`` for the programmatic mode and ``%L`` for the
   logical mode. A second termination modifier on the same binder is an error.
   Modes follow the renaming rules for modifiers. A locally defined type
   named ``L`` still denotes that type. In modifier position GHC supplies the
   short mode names when they are otherwise out of scope.
3. An explicit modifier of kind ``TerminationMode`` requires the extension,
   including ``%P``, qualified names, and type synonyms for the modes. This
   requirement also applies when typechecking a spliced type. Disabling
   warnings about unrecognised modifiers cannot discard a recognized mode.
   The prototype recognizes concrete modes after synonym expansion. General
   family reduction for mode expressions remains an open interaction with
   the type equality principle in `modifiers (#370)`_.
4. Writing a call to ``reflectEq`` requires the extension. A module can still
   import, forward, or call a function whose interface has a logical binder
   with the extension off. The signature imposes the same obligation at
   every call site.

Logical modules (future stage)
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``-XLogicalData`` implies ``-XLogicalTypes``. Each local ``data`` and ``newtype``
declaration must meet the logical datatype rules unless explicitly marked
programmatic. These rules cover positivity, guarded recursion, logical
constructor fields, and universe formation.

``-XLogical`` implies ``-XLogicalData`` and defaults arrows, ``foreach``, and
``forall`` binders written in the module to ``%L``. In addition, GHC must
check the body of each default logical declaration in the logical judgment
and certify its result under the declared assumptions. This obligation
covers local declarations and the dependencies used in logical positions,
including captured variables, helper definitions, imported bindings, and
any dictionaries that the body uses. Check mutually recursive bodies
together. An imported name keeps its original contract. A logical use
requires applicable interface evidence or derivation from available checked
definitions.

An explicit ``%P`` binder changes the premise for that argument. A logical
body can ignore a programmatic argument or use it where the rules permit a
programmatic term. To obtain a logical value from it requires a logical
derivation. The body and result still need checking at logical mode.

A signed value declaration can specify its mode immediately after
``::``. The marker governs the definition. Each binder in the signature
keeps its own mode. For example, in a ``Logical`` module::

    loop :: %P Bool
    loop = loop

    ignore :: %L Bool %P -> Bool
    ignore _ = True

The outer ``%P`` permits ordinary programmatic checking of ``loop``.
The outer ``%L`` on ``ignore`` states the module default explicitly.
The inner ``%P`` lets the caller supply a programmatic argument.
Under ordinary lazy evaluation, ``ignore loop`` returns ``True``.
Liu and Weirich use the same distinction in the signature of
``appendNilEq`` in `System DE §2.2`_. A declaration without a value
signature can use ``{-# PROGRAMMATIC name #-}`` to select programmatic
checking. A failed logical obligation is an error at the definition or use.

A successful logical typing derivation establishes totality under the
declared premises. Composition uses the checked contracts of callees.
When a case demands its scrutinee, the derivation must justify that demand.
The alternatives must cover it and produce a logical result in each
reachable branch.
For recursion, the type checker must also justify termination of each
recursive cycle, for example by structural descent on finite inductive
data or by a checked decrease in a well-founded size order. Exhaustive
equations such as ``spin True = spin False`` and ``spin False = spin True``
supply no decrease. An imported certificate can discharge a callee's
obligation. The caller must still check its actual arguments. This
design requires no second totality inference pass over code already
covered by a logical typing derivation.

A client must distinguish two result guarantees. A legacy certificate
can guarantee a finite result when every input is finite. A checked
logical declaration can guarantee a finite result under the modes of
its own signature. For example, a provider can prove
``ignoreP :: %L Bool %P -> Bool`` with ``ignoreP _ = True``. An
importing logical definition may call it with an arbitrary programmatic
Boolean. In contrast, the legacy certificate for ``idP x = x`` permits
a logical use of ``idP True`` and supplies no evidence for
``idP undefined``. Preserve the distinction across a source-hidden
interface. A change to the result guarantee must invalidate dependent
clients even when the ordinary type stays the same.

The current declaration checker accepts a single lifted nominal equality
result over a closed enumeration without a proof parameter. The signature
can have one retained logical index, for example
``%L foreach (b %L :: Bool) -> b :~: b``. A checked body can use a named
proof result when the callee has checked evidence and its actual arguments
meet its premises. A direct logical equality argument still requires
``Refl`` or a variable bound by a logical arrow.

**Scope of totality analysis.** Logical checking is a type obligation.
Every definition selected as logical must pass, including unused definitions.
Programmatic Haskell retains advisory analysis. The proposed build option
``-ftotality-scope=logical`` restricts the work requested by project-wide
totality reporting flags such as ``-fwrite-totality`` or ``-ddump-totality``.
The compiler uses checked logical contracts and avoids running advisory
termination inference on unrelated programmatic bindings. An argument
marked ``%L`` in a signature does not by itself select the enclosing
definition for logical checking.

An explicit ``{-# TOTAL f #-}`` still requests verification of ``f`` with
its dependencies. At a logical use of a programmatic helper, require
evidence that meets the premises of that use. Preserve provenance for
assumptions such as ``TERMINATING``. Report unselected bindings as outside
the audit if they are counted. They contribute no successes or failures.
The compatibility setting ``-ftotality-scope=all`` retains the existing
selection when an advisory analysis is requested. Neither setting changes
a module's language extensions or disables a logical type error.

The defaults are module-local. Specify how they apply to inferred bindings
and lambdas, instance methods and dictionaries, ``deriving``, and Template
Haskell quotes and splices before admitting those forms. A generated body
subject to the logical default has the same obligation as a written body.
The defaults change what GHC checks and leave the evaluation order of
retained Haskell expressions unchanged.

Typing and evaluation
~~~~~~~~~~~~~~~~~~~~~

A programmatic argument uses ordinary Haskell typing. A logical argument
also needs a derivation at its declared type. In the initial fragment the
value domain is a closed lifted structural datatype. A logical variable
can be forwarded at its declared type. A fully applied constructor is
admissible when every field is admissible at its instantiated type. This
checks the entire finite value, including lazy fields. A programmatic
variable, ``undefined``, or a cyclic binding supplies no such derivation.
The `source contract`_ specifies the admitted conditionals, finite cases,
nonrecursive bindings, and applications of an explicit lambda. The
restriction applies even when the function ignores its argument.

In a module with ``LogicalTypes`` and without ``Logical``, a fully applied
unary call to a named, monomorphic function with no class constraints can
evaluate its ordinary ``Bool`` argument. After zonking and expanding type
synonyms, the result type must be closed and structural. This admits an
observation such as ``Map.null m`` while preserving the container contents'
laziness. An unused call stays lazy.

This rule applies outside `Quick Look inference`_. For example, consider
``report :: Bool %L -> Maybe Bool`` in a module that enables ``LogicalTypes``
alone. Enabling ``ImpredicativeTypes`` makes Quick Look reject the logical
arrow before it checks the operand. This includes ``report True``. The
example compiles when ``DependentTypes`` is also enabled.

If an imported ``curried`` has type ``Bool %L -> Bool %P -> Bool``, the
partial call ``curried b`` requires static evidence that ``b`` is finite.
Calls that instantiate a type parameter, even implicitly, also use the
static argument check. An erased argument requires static evidence of
finiteness.

A programmatic library function can also validate a whole closed
container by matching its representation and rebuilding it. The checked
list and container validators pass the resulting value to a logical
continuation. The continuation can use it in a type. The interface
supplies the finite-value premise for that value. It supplies no nominal
equality to the caller's original operand. The ``Int`` and ``Word`` field
rules check the actual worker layout, including an unpacked scalar
through a nullary newtype. They do not imply any ordering, balance, or
size invariant and do not admit nested nonuniform recursion. See the
`checked container validators`_ and their `source-hidden tests`_.

The mode qualifies the *argument*. The body of a function taking a logical
argument may diverge. For a retained logical binder the callee can inspect
the supplied value. For a specified erased logical binder the caller writes
a type application. A constructor tree or a lexically bound logical index
can supply it. The caller passes no runtime index. A wildcard or an
inference variable cannot stand in for the proof obligation.

For ``reflectEq proof body``, GHC first checks ``proof`` in the surrounding
context. The witness must establish nominal equality between two endpoints
of the same kind. GHC then checks ``body`` with the equality available and
erases the checked use of the witness. This lets a proof justify conversion
in a type in that scope. The new equality is out of scope while GHC checks
its own justification. Unification elsewhere uses its ordinary rules.

The initial evidence rules admit explicitly ascribed ``Refl`` when the
endpoints are already convertible or when the outer context supplies the
required primitive nominal evidence. Composition with checked ``sym``,
``trans``, and congruence uses the corresponding nominal coercion rules.
Decomposing an application requires a matchable head. A boxed witness
variable or a ``Coercible`` constraint alone cannot justify erasure.
An enclosing GADT match continues to evaluate its scrutinee. Reflection
requires a saturated call, the ordinary compilation stage, and immediate
type errors. A deferred error cannot become a proof.

Structural induction
~~~~~~~~~~~~~~~~~~~~

A retained proof can justify a theorem at an erased logical index. For a
datatype with several recursive children, check an exhaustive clause for
each constructor. In a clause, each induction hypothesis has the motive
instantiated at one immediate recursive field and the same fixed parameters.
GHC checks the nominal equality for the constructor from these hypotheses.
A previously checked theorem can be instantiated in a branch when its
arguments are finite. In particular, applying commutativity to subtree
sizes needs evidence that ``size`` maps finite trees to finite naturals.

The initial native implementation checks a boxed theorem at one erased
index of closed structural kind. It checks the source equations, the calls
to the children, and the totality of auxiliary proofs. Core Lint separately
checks coverage, scope, each nominal coercion, and the operands of each
auxiliary theorem. It consumes this evidence before emitting a boxed
``Refl``. A caller that demands the exported witness gets the constructor.

Proposed Library Change Specification
-------------------------------------

The prototype exports the following interface from ``GHC.TerminationMode``
in ``base``::

    type data TerminationMode = Logical | Programmatic
    type L = Logical
    type P = Programmatic

    reflectEq :: forall {k} (a :: k) (b :: k) r.
                 (a :~: b) -> ((a ~ b) => r) -> r

The type describes the equality available to the body. The compiler checks
the extra evidence and saturation conditions at uses of the recognized
name, including re-exports. The ordinary library definition alone cannot
implement the erasure rule. For an upstream experiment we propose exposing
the interface through ``ghc-experimental``. Moving that API into upstream
``base`` would require a Core Libraries Committee proposal.

Examples
--------

A provider uses only the new extension::

    {-# LANGUAGE LogicalTypes #-}
    module Truth (truth) where

    truth :: Bool %L -> Bool
    truth b = if b then True else False

An ordinary client can write ``truth False``. It cannot write
``f :: Bool -> Bool; f b = truth b``: the premise for ``b`` is missing.
A provider can write ``f :: Bool %L -> Bool`` and forward ``b``.
A different function of type ``Bool %L -> Maybe Bool`` may return
``Just undefined``. Its result has no logical guarantee.

Here is the library theorem. The definitions of ``size`` and ``mirror``
work for every element type. The erased binder uses the closed kind
``Tree Bool``. This example also enables ``DependentTypes``::

    retained :: foreach (t %L :: Tree Bool) -> size (mirror t) :~: size t
    retained (Leaf _) = Refl
    retained (Fork l r) = case retained l of
      Refl -> case retained r of
        Refl -> case plusComm (size r) (size l) of Refl -> Refl

    mirrorSize :: forall (t %L :: Tree Bool). size (mirror t) :~: size t
    mirrorSize = reflectEq (retained t) Refl

``mirror`` exchanges the children of a fork. Both recursive equalities and
commutativity of addition are necessary to justify this proof. A client
can now convert an index while leaving the payload lazy::

    data Tagged (n :: Nat) a = Tagged a

    retag :: forall (t %L :: Tree Bool) a.
             Tagged (size (mirror t)) a -> Tagged (size t) a
    retag xs = case mirrorSize @t of Refl -> xs

See the `library definitions`_, the `complete proof`_ including the
arithmetic lemmas, and the `separately compiled client`_.

Target example: an ordinary proof module
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The `complete proof`_ includes an arithmetic lemma. The proposed defaults
let it use ordinary recursive equations without writing ``%L`` on each
binder. The dependent signature states the proposition. This example
specifies the intended behavior of a future implementation::

    {-# LANGUAGE DataKinds, DependentTypes, GADTs, Logical, TypeOperators #-}

    import Data.Type.Equality ((:~:)(Refl))

    data Nat = Z | S Nat

    plus :: Nat -> Nat -> Nat
    plus Z     y = y
    plus (S x) y = S (plus x y)

    plusZero :: foreach (n :: Nat) -> plus n Z :~: n
    plusZero Z     = Refl
    plusZero (S n) = case plusZero n of Refl -> Refl

GHC must accept the proof. The equations cover both constructors and the
recursive calls decrease on a field. Replacing the base case with
``plusZero Z = undefined`` must fail even if no client calls it. A recursive
call on the original ``S n`` instead of ``n`` must also fail without a
valid decrease derivation. A client can use the checked proof through
reflection to convert an index involving ``plus n Z`` to ``n``.

The same module could define a search with no empty-list case::

    searchTrue :: [Bool] %P -> Bool
    searchTrue (True  : _)  = True
    searchTrue (False : bs) = searchTrue bs

As written, ``-XLogical`` must reject this definition because the empty
list has no equation. Writing ``searchTrue :: %P [Bool] %P -> Bool``
selects programmatic checking for this body. An unchecked result such as
``searchTrue []`` still fails in a logical position.

Target example: zero-bounds-check, zero-copy mutable arrays
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The example below illustrates the target language combining
``-XDependentTypes``, ``-XLinearTypes``, and ``-XLogicalTypes``. The
prototype accepts the signatures of ``readUnchecked`` and ``writeUnchecked``
below, with a logical proof as an ordinary retained argument. Logical
constructor fields, calls as proofs, and erased proofs remain target stages::

    {-# LANGUAGE DependentTypes, LinearTypes, LogicalTypes #-}

    -- Inductive strict-inequality proof k < n in %L.
    data Lt (k :: Nat) (n :: Nat) where
      LtZero :: forall (m :: Nat). Lt Zero (Succ m)
      LtSucc :: forall (k :: Nat) (m :: Nat). Lt k m -> Lt (Succ k) (Succ m)

    -- Structural bounds lemma in %L.
    weakenLt :: forall (k :: Nat) (n :: Nat). Lt k n %L -> Lt k (Succ n)
    weakenLt LtZero     = LtZero
    weakenLt (LtSucc p) = LtSucc (weakenLt p)

    -- Unchecked MutableArray primop wrappers (readArray# / writeArray#),
    -- gated on a linear (%1) handle and a logical (%L) proof.
    readUnchecked
      :: forall (k :: Nat) (n :: Nat) a.
         Lt k n %L -> Idx k -> MutArr n a %1 -> (Ur a, MutArr n a)

    writeUnchecked
      :: forall (k :: Nat) (n :: Nat) a.
         Lt k n %L -> Idx k -> a -> MutArr n a %1 -> MutArr n a

    -- Programmatic (%P) boundary: validate an untrusted index once,
    -- then run an in-place (%1) loop with zero runtime bounds checks.
    scalePrefix
      :: forall (n :: Nat).
         Int -> MutArr n Double %1 -> Either BoundsError (MutArr n Double)
    scalePrefix hi arr = case checkBounds hi arr of
      Left err -> Left err
      Right (CheckedIdx @k idx proof arr1) ->
        -- %P code calls %L functions directly (%L <= %P).
        -- Passing `undefined` or a diverging %P term as the %L proof is
        -- rejected statically. The callee never evaluates the proof.
        Right (go proof idx arr1)
      where
        -- stepDown decrements the runtime index and derives the logical
        -- predecessor proof without forcing `p` at runtime.
        go :: forall (k :: Nat).
              Lt k n %L -> Idx k -> MutArr n Double %1 -> MutArr n Double
        go p idx a =
          case readUnchecked p idx a of
            (Ur x, a1) ->
              let a2 = writeUnchecked p idx (x * 2.0) a1
              in case stepDown p idx of
                   Nothing             -> a2
                   Just (Prev idx' p') -> go p' idx' a2

Three extensions compose here with a small trusted base:

* ``-XDependentTypes`` links the runtime index ``Idx k`` and array length
  ``MutArr n Double`` to the bounds proof ``Lt k n``.
* ``-XLinearTypes`` (``%1``) enforces unique ownership of ``MutArr n Double``
  so ``writeUnchecked`` mutates the underlying ``MutableArray`` in place
  without copying.
* ``-XLogicalTypes`` (``%L``) rejects ``undefined`` or partial ``%P`` terms
  as the proof.

Because ``%L`` is a sub-mode of ``%P``, ordinary ``%P`` boundary code calls
``%L`` proofs directly. The inner loop runs no bounds checks, forces no
proofs, and allocates no array copies. A retained proof still costs one
argument in each call. An erased premise, ``forall (p %L :: Lt k n) ->``,
would remove that cost. Erasure belongs to the quantifier, so the example
needs no multiplicity for it. More general
recursive bounds proofs (such as stride or midpoint lemmas) can be verified
directly in Core Lint when combined with ``-XSizedTypes``.

Effect and Interactions
-----------------------

* **Relevance and multiplicity.** Retention determines whether a value is
  available at runtime. Multiplicity constrains its use. A termination mode
  specifies what the caller must establish. The ordinary logical arrow in
  the initial implementation has multiplicity ``Many`` and is unmatchable.
  The orthogonality of these properties does not implement every combination.
  See `Linear Types (#111)`_, `matchability (#242)`_, and `modifiers (#370)`_.
* **General recursion and laziness.** Existing Haskell functions may still
  diverge or throw. Ordinary ``case``, ``seq``, and equality eliminators
  retain their demand behavior. A declaration's type alone does not make
  an arbitrary call admissible as a logical result.
* **Separate compilation.** Modes are part of the type recorded in an
  interface. A client can check a call with the provider's source hidden.
  Turning off an extension in the client cannot weaken an imported contract.
* **Relation to System DE.** The paper's logical and programmatic judgments,
  scoped equality reflection (Fig. 4, ``E-Reflect``), and induction (Fig. 6)
  specify the corresponding rules. The authors prove weak normalization for closed
  logical terms and study erasure under call-by-name evaluation with
  strict naturals. Their
  mechanization does not establish a correspondence with GHC's lazy Core,
  STG, exceptions, or ``seq``. The `implementation comparison`_ records the
  rules supported by this compiler.

Costs and Drawbacks
-------------------

Interfaces and compiler tooling must preserve the mode. Explicit source
reflection adds a proof-checking step. An extension user can encounter a
rejected logical argument even when they know the expression terminates.
For example, the checker accepts a written constructor tree in a visible
type application; a named expression requires its own admission rule.
Library authors must decide which callers can reasonably satisfy a logical
signature.

Backward Compatibility
----------------------

The default arrow remains programmatic. Existing ``%1`` and matchability
annotations keep their meanings. The extension adds no Haskell-wide
termination check. Early users of the fork who wrote a mode or invoked
``reflectEq`` under ``DependentTypes`` must add ``LogicalTypes``. A module
that only consumes an exported theorem can keep its language settings.
A compiler upgrading the modal Core/interface representation must rebuild
libraries whose interfaces use that representation.

Alternatives
------------

* **Demand the witness at runtime.** Ordinary equality elimination already
  does this and is appropriate for a proof supplied by an arbitrary caller.
  It cannot run structural recursion on an erased index.
* **Pass a singleton for the index.** A ``Sing t`` gives the callee a
  runtime value on which to perform induction. This fits an API whose
  caller already has that witness. Requiring it here would change the
  calling convention of ``retag`` and exclude callers that have only an
  erased ``t``. See Eisenberg and Weirich's `singleton encoding`_.
* **Infer reflection for every equality match.** Erasing a match on
  ``undefined :: Bool :~: Bool`` changes evaluation. An explicit operation
  lets the program state where a static justification is required.
* **Imply the feature from DependentTypes.** This makes proof reflection
  available whenever a user wants an indexed datatype. Independent
  extensions also let a library use logical ordinary arrows on their own.
* **Use binder contracts alone.** ``-XLogicalTypes`` can put a logical argument
  contract on a programmatic function. The logical module proposal adds a
  result obligation so a proof author can require that GHC check every
  logical declaration.

Scoped explicit universe stratification under ``-XLogicalTypes``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

An alternative to Variant A's inferred ``L0``/``L1`` stratification is to add
explicit universe-level syntax scoped strictly under ``-XLogicalTypes`` — for
example, ``Type 0``, ``Type 1``, and universe polymorphism
``forall l. ... Type l``, following prior art in Agda (``Set l`` / ``Level``),
Lean 4 (``Type u`` / ``Sort u``), and Rocq (``Type@{u}``).

* **Advantages.** Explicit levels support universe-polymorphic logical
  libraries, logical large eliminations returning ``Type 0`` inside ``%L``, and
  in-language normalization or semantic-model proofs that quantify over a
  smaller universe level from a larger one.
* **Drawbacks.** Explicit levels introduce new surface syntax, universe-level
  constraint solving, and Core/interface representation for level variables,
  adding complexity that most ``-XLogicalTypes`` users do not need for ``L0``
  inductive datatypes and ``L1`` polymorphic helpers.

Variant A starts with inferred ``L0``/``L1`` stratification (zero syntax
changes, zero changes outside ``-XLogicalTypes``, and on-demand checking of
ordinary imports) and stages smoothly to optional explicit
``Type 0`` / ``Type 1`` / ``forall l`` under ``-XLogicalTypes`` later if
logical large eliminations or in-Dependent-Haskell normalization proofs require
explicit level polymorphism. ``-XSizedTypes`` stays orthogonal to both designs.

Deferred extensions
-------------------

Evaluated programmatic values
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The value rule (TMVAL) in `Combining Proofs and Programs`_ (§3.3 and
Lemma 6) uses a property of *mobile* types. At those types the logical and
programmatic fragments contain the same values. The proof relies on
call-by-value semantics. A variable in lazy Haskell can instead name a thunk.

With ``-XLogicalTypes``, a successful case alternative of the form
``b@True`` establishes a logical value for its outer as-pattern binder.
The constructor must belong to a closed enumeration whose constructors
all have no fields. The branch can pass ``b`` to a logical argument or use
it as a logical index. The enclosing case evaluates the original
scrutinee even when the branch uses ``b`` only in an erased argument.
A wildcard or a lazy pattern does not establish this evidence.

Ordinary equality elimination can use a match on ``Refl``. Extending the
mobility rule to an alias of that equality witness is a separate proposal.
A general rule for hereditarily strict datatypes also needs a value
invariant for each field and a proof that lazy evaluation and Core
optimization preserve it. For example, matching the outer constructor
of ``Just undefined`` leaves its field unevaluated.

Small functional extensionality
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

`System DE §5.4`_ leaves functional extensionality open. The initial
rule applies to nondependent, unmatchable logical arrows between closed
structural index types. To introduce extensional evidence for ``f`` and
``g``, GHC must check both functions and the pointwise proof in the
logical judgment, including their computational dependencies. The proof
must establish ``f x :~: g x`` for an arbitrary logical input ``x``.
The declaration's checking mode determines eligibility. A language
pragma alone supplies no derivation. A ``%P`` declaration can call an
exported projection at a logical argument. Only a logical declaration
can introduce the evidence.

Consider ``Nat`` with constructors ``Z`` and ``S``. Define addition by
recursion on its first argument. A proof by induction shows that
adding zero on the right preserves every logical natural number::

    project :: %L foreach (n %L :: Nat) -> plus n Z :~: n
    project n =
      funext @(\n -> plus n Z) @(\n -> n)
        (let prove :: foreach (m %L :: Nat) -> plus m Z :~: m
             prove Z     = Refl
             prove (S m) = case prove m of Refl -> Refl
         in prove)
        (\w -> funextAt w n)

Both endpoint functions have the same expected kind, ``a %L -> b``.
Here ``plus n Z`` determines that ``a`` and ``b`` are ``Nat``. The
two type lambdas use the ordinary ``\n -> ...`` syntax. A named endpoint
can state the same kind explicitly as ``Nat %L -> Nat``. An endpoint
with a declared programmatic arrow fails the kind check.

GHC checks the endpoints and the proof at the introduction. Within the
lambda, ``funextAt w n`` applies that proof at the checked argument
``n``. The name ``w`` can occur only in this operand position. A client
can import ``project`` and match its result on ``Refl`` to rewrite the
index at that argument.

For an imported pointwise proof, the compiler needs a checked derivation
or an interface certificate that records the relevant logical premises.
A termination verdict alone does not establish how the provider obtained
its equality evidence.

Eliminate this evidence only at checked logical index positions. For
example, at finite logical inputs ``n`` and ``m``, a verified transport
can change two indices ``f n`` and ``f m`` to ``g n`` and ``g m``.
Ordinary Haskell may call that transport subject to its signature.
In particular, the provider and a client with only its interface must
both preserve the argument obligations. Erasure of a witness requires
a logical derivation for that witness. If an ordinary caller can supply
a partial computation of the evidence type, its type alone cannot
justify erasing the demand for evidence.

For example, let ``q`` prove ``f x :~: g x`` for every logical ``x``.
Given logical indices ``n`` and ``m`` and a value
``pair :: Pair (f n) (f m)``, the following expression has type
``Pair (g n) (g m)``::

    case q n of
      Refl -> case q m of
        Refl -> pair

The initial rule must not yield an ordinary function equality
``f :~: g``. Such a value allows a client to match on ``Refl`` in any
context. A transport polymorphic in an arbitrary carrier ``c`` at the
function kind has the same problem: instantiate ``c`` with
``(:~:) f`` and transport ``Refl`` to recover ``f :~: g``. A wrapper
that exposes either operation also violates the restriction. The rule
supplies no matchability, injectivity, or decomposition of applications.
A future unrestricted result needs a separate contextual justification.

For example, consider these two functions with logical ``Bool`` inputs::

    constantTrue _     = True
    matchTrue True     = True
    matchTrue False    = True

A proof by cases can show that their results agree at every logical
``Bool``. With the corresponding programmatic arrows, ``constantTrue
undefined`` returns ``True`` and ``matchTrue undefined`` diverges. Checking
the proof at introduction is insufficient if later congruence, type
reduction, or optimization can apply the functions at a partial argument.
For the initial rule, elaborate each projection to an application of
the checked pointwise proof at its logical argument. Use the resulting
Core to check the model correspondence, including demand across a
module interface. A future rule that yields nominal equality of the
functions would also have to justify substitution, coercion projection,
apartness and erasure in every context that can consume that equality.
The initial implementation does not need such a coercion.

Unresolved Questions
--------------------

Which additional evidence forms can GHC validate compositionally for
imported logical functions, open payload kinds, and genuinely dependent
motives? What correspondence theorem connects the checked evidence to
call-by-need evaluation and observable sharing? Which combinations of mode,
multiplicity, and matchability have a checked calling convention? These
questions affect expansion beyond the initial fragment.

Implementation Plan
-------------------

The stages below have separate acceptance criteria. The rule-by-rule
`implementation comparison`_ records the current evidence and outstanding
premises. Each stage keeps ordinary calls, including calls from a source-hidden
client, compatible with the imported mode.

1. **Modes, explicit reflection, and a first erased theorem.** Preserve
   binder modes in Core, Lint, and interfaces. Require the extension at
   source introduction and preserve demand at ordinary equality matches.
   For the branching fragment, check ``size (mirror t) :~: size t`` in a
   user library and force the exported witness in a separate native client
   at ``-O0`` and ``-O2``. Test missing hypotheses, partial proof helpers,
   and partial or cyclic lemma operands.
2. **Logical results and relative totality.** GHC certifies supported structural
   results for named functions such as ``copy``, including across module
   interfaces.
   Extend to higher-order and dependent results only when the corresponding
   abstraction, application, and substitution judgments are checked.
   For the full target, compile a client with the provider's source hidden.
   Tie the interface evidence to the checked body, its input assumptions,
   and the transitive dependencies that justify it. Check recompilation
   when a body or dependency changes without a signature change, including
   helper definitions, dictionaries, and applicable rewrite rules. Reject
   stale evidence and recheck consumers that depended on it.
3. **Full modal formation and evidence.** Implement the sort and context
   judgments, the mode on equality itself, general reification, reflection,
   and the remaining congruence and projection rules. Check negative
   examples where evidence captures a binder local to congruence or tries
   to derive logical typing from a programmatic term. Cover the full
   natural-number eliminator and its two computation rules.
4. **Correspondence and backend qualification.** GHC verifies supported
   logical Core evidence before erasure even with ``-dcore-lint`` off.
   The `pre-erasure verification test`_ exercises these checks. Require the
   ordinary driver to verify the full contract after evidence-changing
   transformations and before erasure, with optional lint off. Relate the
   accepted Core evidence to the formal rules. Validate substitution and
   reduction, then connect erasure to GHC evaluation. Compare a term before
   and after erasure, including cases with a demanded exception, ignored
   bottom, lazy constructor fields, and a shared argument. Check every claimed
   backend. Record the
   Haskell-specific proof obligations separately from those for the paper's
   calculus. Run the separate-compilation and pre-erasure controls at
   ``-O0`` and ``-O2``, including evidence made invalid by optimization.
5. **Logical consistency and default-mode ergonomics.** Extend the positivity,
   guarded-recursion and universe checks from the supported logical positions
   to the full fragment. Relate these checks to a calculus with normalization
   (for example, via Normalization by Evaluation), progress and canonical forms
   that establish uninhabitedness of ``Void``. Once the core logical-mode
   syntax stabilizes, implement the logical module defaults and the explicit
   declaration opt-out. Establish soundness, termination, and completeness
   of checking against the declarative fragment. Compile the ordinary proof
   module and its rejected variants, including a partial captured or
   imported helper and a failed declaration with no client.

The native producer currently requires
``-fchecked-native-nat-transport``. The portable language contract requires
consistent semantics across supported backends. Full System DE conformance
requires the later stages and a documented correspondence argument.

References
----------

* Yiyun Liu and Stephanie Weirich, `Dependently-Typed Programming with
  Logical Equality Reflection <https://doi.org/10.1145/3607852>`_, ICFP 2023.
  See also the `authors' mechanization`_.
* Richard Eisenberg, `Dependent Types in Haskell: Theory and Practice
  <https://arxiv.org/abs/1610.07978>`_, 2016, and the `dependent type
  design principles (#378)`_. Proposal #378 separates dependent types
  from a requirement to demonstrate termination for ordinary programs.

.. _Liu and Weirich's System DE: https://electriclam.com/papers/systemde.pdf
.. _System DE §2.2: https://electriclam.com/papers/systemde.pdf#page=5
.. _authors' mechanization: https://github.com/yiyunliu/LogicProgram/tree/ad37a65ffac3822040ea8a6094b86f16e62bf2c7/coq
.. _System DE §5.4: https://electriclam.com/papers/systemde.pdf#page=24
.. _Combining Proofs and Programs: https://www.seas.upenn.edu/~sweirich/papers/popl14-trellys.pdf
.. _induction motive lemmas: https://github.com/TharkunAB/dependent-haskell-core/blob/52dbf5818eca62d1f0bca7bc55c4ff3b47fa5af4/src/DHCore/Dep/SystemDE/LogicalRel.hs#L929-L1001
.. _terminates under the modeled call-by-need semantics: https://github.com/TharkunAB/dependent-haskell-core/blob/52dbf5818eca62d1f0bca7bc55c4ff3b47fa5af4/src/DHCore/Dep/SystemDE/Soundness.hs#L1676-L1706
.. _adequacy theorem: https://github.com/TharkunAB/dependent-haskell-core/blob/52dbf5818eca62d1f0bca7bc55c4ff3b47fa5af4/src/DHCore/Dep/EraseThm/CallByNeed/Adequacy.hs#L1436-L1445
.. _weak-head normalization: https://github.com/TharkunAB/dependent-haskell-core/blob/52dbf5818eca62d1f0bca7bc55c4ff3b47fa5af4/src/DHCore/Dep/Logical/Fundamental.hs#L1456-L1466
.. _uninhabitedness of empty datatypes: https://github.com/TharkunAB/dependent-haskell-core/blob/52dbf5818eca62d1f0bca7bc55c4ff3b47fa5af4/src/DHCore/Dep/Logical/Consistency.hs#L122-L143
.. _separate compilation test: ../../../testsuite/tests/dependent/should_run/SystemDELogicalReturnIface.sh
.. _recursive logical result test: ../../../testsuite/tests/dependent/should_run/SystemDETotalLogicalReturn.sh
.. _pre-erasure verification test: ../../../testsuite/tests/dependent/should_run/SystemDEPreErasureVerify.sh
.. _dependent type design principles (#378): https://ghc-proposals.readthedocs.io/en/latest/proposals/0378-dependent-type-design.html
.. _Linear Types (#111): https://ghc-proposals.readthedocs.io/en/latest/proposals/0111-linear-types.html
.. _matchability (#242): https://ghc-proposals.readthedocs.io/en/latest/proposals/0242-unsaturated-type-families.html
.. _modifiers (#370): https://ghc-proposals.readthedocs.io/en/latest/proposals/0370-modifiers.html
.. _source contract: ../SYSTEM-DE-MODALITY.md#source-contract
.. _Quick Look inference: ../../users_guide/exts/impredicative_types.rst#impredicative-polymorphism
.. _implementation comparison: ../SYSTEM-DE-MODALITY.md#correspondence-with-the-paper
.. _library definitions: ../../../testsuite/tests/ghc-api/nat_induction/InductionTree.hs
.. _complete proof: ../../../testsuite/tests/ghc-api/nat_induction/TreeMirrorSize.hs
.. _separately compiled client: ../../../testsuite/tests/ghc-api/nat_induction/TreeProofClient.hs
.. _singleton encoding: https://repository.brynmawr.edu/compsci_pubs/10/
.. _totality checker: ../../../compiler/GHC/Tc/Gen/Totality.hs

.. _checked container validators: ../../../testsuite/tests/dependent/should_run/LogicalContainerValidators.hs
.. _source-hidden tests: ../../../testsuite/tests/dependent/should_run/LogicalContainers.sh

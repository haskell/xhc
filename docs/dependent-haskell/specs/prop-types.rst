Proof-irrelevant propositions for Haskell
=========================================

.. highlight:: haskell
.. header:: Local proposal draft for the experimental dependent Haskell compiler.
.. sectnum::

.. note::

   **UNFINISHED**. GHC does not implement this proposal.

   **TODO** Specify when a type family may inspect a proof index.
   Check that the rule rejects the definition of
   ``ObserveProof`` below because it distinguishes proofs.

   **TODO** Prove that the rules in "Projection from equal propositions and
   types" are sufficient for consistency. The draft shows only that they
   reject the known derivations of ``FalseP``.

   See ``DHCore.Dep.Prop.Elimination`` in ``dependent-haskell-core`` for
   a model of proof erasure and elimination.

.. contents::

Introduce ``-XPropTypes``. This extension adds ``Prop :: Type``, a third
top-level term-classifying sort alongside ``TYPE r`` and ``CONSTRAINT r``.
Unlike ``TYPE r`` and ``CONSTRAINT r``, ``Prop`` takes no ``RuntimeRep``
parameter: every inhabitant of a ``Prop``-kinded type has mandatory ``%0``
usage and zero-bit (``ZeroBitRep``) runtime erasure. The proposed conversion
rule equates well-typed proofs of the same proposition, subject to the
congruence restrictions below. A strict elimination wall in ``GHC.Tc.Gen.Match`` and
``GHC.Core.Lint`` restricts pattern matching on ``Prop`` values into ``TYPE r``
and ``CONSTRAINT r`` to empty datatypes and propositional equality ``EqP``.
Totality checking in ``GHC.Tc.Gen.Totality`` and ``GHC.Core.Termination``
blocks programmatic bottoms from inhabiting ``Prop``. ``Prop`` is
intuitionistic by default and supports opt-in classical axioms in
``Data.Prop.Classical`` as well as zero-cost solver plugin certificates.

Motivation
----------

Dependent Haskell (``-XDependentTypes``) and System DE (``-XLogicalTypes``)
allow types to depend on runtime values and static proof witnesses. When proofs
live in ``Type`` (``TYPE LiftedRep``), programmers encounter four recurring
obstacles:

1. **Proof-transport boilerplate in indexed types.**
   Suppose a bounded index carries a proof field::

       data Fin (n :: Nat) = MkFin (k :: Nat) (Lt k n)

   If two functions construct proofs ``p1 :: Lt k n`` and ``p2 :: Lt k n`` by
   different lemmas, GHC treats ``MkFin k p1`` and ``MkFin k p2`` as distinct
   type-level indices. A value of type ``Vec a (toNat (MkFin k p1))`` fails to
   unify with ``Vec a (toNat (MkFin k p2))`` unless the programmer writes
   explicit proof-irrelevance lemmas and casts through ``Refl``. With
   ``-XPropTypes``, placing ``Lt k n :: Prop`` makes ``p1`` and ``p2``
   definitionally equal without manual transport.
2. **Runtime memory and demand overhead.**
   An ordinary GADT witness in ``Type`` allocates heap closures and forces
   evaluation when pattern-matched unless the caller manually erases it with
   ``forall`` or ``reflectEq``. Erasing every proof field by hand changes
   constructor signatures and prevents ordinary data abstraction over refined
   values such as ``Subset a p``. A ``Prop`` field always occupies zero bits in
   heap layouts and zero registers in function calls.
3. **Impredicative logic without breaking predicative universes.**
   Soundness of ``-XLogicalTypes`` requires universe stratification (see
   ``logical-equality.rst`` and ``stratified-types.rst``). Predicative types
   cannot form impredicative propositions such as ``forall (a :: U u). P a`` or
   existential predicates inside ``U L0`` without raising the universe level.
   An impredicative ``Prop`` sort at the bottom of the hierarchy (matching
   Rocq's ``SProp`` and Lean 4's ``Prop``) allows arbitrary logical
   quantification without introducing Girard's or Hurkens' paradox.
4. **Zero-cost integration with classical axioms and external solvers.**
   Programs that verify invariants with SMT solvers, equality saturation, or
   proof search do not need executable proof objects at runtime. Representing
   those obligations in ``Prop`` lets external solver plugins discharge them
   directly with zero runtime cost while keeping computational ``%L`` code
   constructive.

Why ``Prop`` is a sort and not a ``%`` modifier
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

GHC Proposal #370 (``-XModifiers``) uses ``%`` annotations on arrows and
binders to classify usage (``%1``, ``%Many``), matchability (``%Matchable``,
``%Unmatchable``), and termination mode (``%L``, ``%P``). Those modifiers
specify how a function or binder treats a specific argument occurrence.

Proof irrelevance and impredicativity are properties of a *type*, not of a
single binder:

* **Type-level definitional irrelevance.** If ``p, q :: P`` appear inside a
  type application ``F p`` and ``F q``, GHC's type equality check ``eqType``
  must equate ``p`` and ``q`` everywhere ``P`` occurs, including inside GADT
  indices, promoted data constructors, and type-family arguments. A binder
  modifier such as ``%0`` marks erasure at one arrow; it does not equate two
  distinct inhabitants of ``P`` in types.
* **Impredicative formation.** Universal quantification ``forall (x :: A). B``
  belongs to ``Prop`` whenever ``B :: Prop``, regardless of the universe level
  of ``A``. Formation of the resulting type depends on the kind of ``B``, not
  on a modifier on the binder ``x``.
* **Uniform elimination control.** Every case expression scrutinizing a value
  of type ``P :: Prop`` must respect the elimination wall across all modules.
  Classifying ``P`` by kind ``Prop`` attaches that invariant to the datatype
  itself and enforces it automatically in Core Lint.
* **Exclusion of runtime observations.** Because ``Prop`` is not ``TYPE r``,
  polymorphic functions over ``a :: TYPE r`` such as ``seq``, ``Typeable``,
  and ``Coercible`` cannot accept ``Prop`` types. No separate modifier check
  is required to prevent runtime forcing or representation casting of proofs.

Why ``CONSTRAINT ZeroBitRep`` is not sufficient
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

GHC already uses ``CONSTRAINT ZeroBitRep`` for closed, compiler-solved
relations: primitive nominal equality ``(~#)``, representational equality
``(~R#)``, and the sized-type constraints ``(<#)``, ``(<=#)``, and
``SizeSub#`` over the abstract index kinds ``Size :: Type`` and
``ExtSize :: Type`` (see ``sized-types.rst``). That representation works well
for closed relations with three specific properties:

1. **Fixed evidence algebra.** The constraint solver (``GHC.Tc.Solver.Equality``
   and ``GHC.Tc.Solver.Irred`` / ``GHC.Core.Size``) synthesizes all evidence
   automatically from built-in axioms. Users do not declare new constructors.
2. **Implicit dictionary passing.** Constraints appear to the left of ``=>``,
   and GHC discharges them via global canonicalization and instance resolution.
3. **No user-defined induction or case elimination.** Programmers do not write
   recursive proof functions that construct or match on user-defined
   ``CONSTRAINT ZeroBitRep`` datatypes.

Open user-defined propositions—such as ``Sorted xs``, ``Even n``,
``Reachable g u v``, ``OrP p q``, and ``ExistsP a p``—need the opposite
properties:

* Users declare arbitrary inductive datatypes ``data P ... :: Prop`` with
  explicit constructors.
* Programmers construct proof terms explicitly using recursive functions,
  combinators, and local lemmas rather than global typeclass search.
* Propositions compose inside ordinary data constructors (``Subset a p``),
  function arrows (``p -> q``), and impredicative quantifiers without invoking
  the class-instance coherence rules of ``Constraint``.
* Equality between arbitrary user-defined ``Prop`` inhabitants requires
  definitional proof irrelevance in ``eqType`` and ``tcUnifyTy``, which
  ``Constraint`` does not provide in general.

Proposed Change Specification
-----------------------------

The ``Prop`` sort and kinding rules
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``-XPropTypes`` introduces the wired-in nullary primitive type constructor
``Prop`` in ``GHC.Internal.Prop`` (re-exported by ``Data.Prop``)::

    type Prop :: Type

In programmatic GHC Core (``%P``), ``Prop`` has kind ``Type``, matching
``TYPE r :: Type`` and ``CONSTRAINT r :: Type``. Under ``-XStratifiedTypes``
in logical mode (``%L``), ``Prop`` inhabits the base universe ``U L0`` (see
``stratified-types.rst``).

``Prop`` takes **no** ``RuntimeRep`` argument. Every type ``P :: Prop`` has
fixed runtime representation ``ZeroBitRep`` (zero primitive ``PrimRep`` slots,
``isZeroBitTy P == True``).

The kinding rules for function and quantified types targeting ``Prop`` are:

1. **Impredicative universal quantification.** If ``A :: k`` (for any kind
   ``k``, including ``Type``, ``TYPE r``, ``Prop``, ``U u``, or ``Size``) and
   ``x :: A |- B :: Prop``, then::

       (forall (x :: A). B) :: Prop
       (forall (x :: A) -> B) :: Prop
       (foreach (x :: A) -> B) :: Prop
       (A -> B) :: Prop
       (C => B) :: Prop

   Quantifying over a large type ``a :: U u`` or ``a :: Type`` produces a type
   in ``Prop`` without raising its universe level.
2. **Arrows from ``Prop`` to ``TYPE r`` or ``CONSTRAINT r``.** If
   ``P :: Prop`` and ``R :: TYPE r``, then ``(P -> R) :: Type`` (specifically
   ``TYPE LiftedRep``) with mandatory argument usage ``%0``. If
   ``R :: CONSTRAINT r``, then ``(P -> R) :: CONSTRAINT r``.
3. **No ``TYPE r`` or ``CONSTRAINT r`` subtyping.** ``Prop`` is disjoint from
   ``TYPE r`` and ``CONSTRAINT r``. A type variable ``a :: TYPE r`` cannot
   instantiate to a ``Prop`` type, and a ``Prop`` type cannot appear to the
   left of ``=>`` unless wrapped in a dedicated constraint class.

Source syntax and ``data ... :: Prop`` declarations
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

1. ``-XPropTypes`` is an opt-in language extension. It implies
   ``-XStandaloneKindSignatures``, ``-XPolyKinds``, and ``-XLogicalTypes``.
   The proposed logical fragment assumes the predicative universe rules in
   ``stratified-types.rst``. The interaction with modules that omit
   ``-XStratifiedTypes`` remains open.
   Importing a module that exports ``Prop`` datatypes or functions whose types
   mention ``Prop`` does not require the client to enable ``-XPropTypes``
   unless the client defines a new ``Prop`` datatype, writes ``Prop`` in a
   signature, or imports ``Data.Prop``.
2. **Propositional datatype declarations.** Programmers declare user-defined
   propositions using standalone kind signatures or GADT result kinds ending in
   ``Prop``::

       type Even :: Nat -> Prop
       data Even n where
         EvenZ :: Even Z
         EvenS :: Even n -> Even (S (S n))

       data OrP (p :: Prop) (q :: Prop) :: Prop where
         InlP :: p -> OrP p q
         InrP :: q -> OrP p q

3. **Well-formedness of ``Prop`` datatypes.** Every ``data P ... :: Prop``
   declaration must satisfy four checks:

   * **Strict positivity.** Every recursive occurrence of ``P`` (and every peer
     in its datatype SCC) must satisfy ``GHC.Core.Positivity.isStrictlyPositiveDatatype``.
     Non-positive declarations such as ``data Bad :: Prop where MkBad :: (Bad -> FalseP) -> Bad``
     are rejected.
   * **No strictness or UNPACK annotations.** Bang patterns (``!``) and
     ``UNPACK`` pragmas on constructor fields of a ``Prop`` datatype are
     compile-time errors. Under ``-XStrictData``, fields of a ``Prop`` datatype
     do not receive implicit bangs because ``Prop`` values never exist at
     runtime.
   * **No ``newtype ... :: Prop``.** Propositional datatypes use ``data``.
     Because every ``Prop`` value erases unconditionally to zero bits, a
     ``newtype`` representation provides no additional runtime optimization and
     would expose representational coercions.
   * **No ``deriving`` of runtime classes.** Standard ``deriving`` clauses for
     ``Eq``, ``Ord``, ``Show``, ``Generic``, ``Typeable``, and ``Data`` are
     rejected on ``Prop`` datatypes because their class parameters have kind
     ``Type``, not ``Prop``.
4. **Coinductive ``Prop`` datatypes.** Combining ``{-# COINDUCTIVE B #-}``
   with ``data B ... :: Prop`` is permitted under ``-XSizedTypes`` for
   proof-irrelevant bisimulations (such as ``Bisim :: Size -> Stream Infty a -> Stream Infty a -> Prop``),
   subject to the polarized size-variance rules in ``sized-types.rst``.

Built-in connectives and ``Squash``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``GHC.Internal.Prop`` provides the core propositional connectives and the
propositional truncation operator ``Squash``:

* **Propositional truncation (``Squash``).**
  ``Squash :: forall {r :: RuntimeRep}. TYPE r -> Prop`` embeds any logical
  type into ``Prop`` by discarding its computational content::

      type Squash :: forall {r :: RuntimeRep}. TYPE r -> Prop
      data Squash a where
        Squash :: forall {r :: RuntimeRep} (a :: TYPE r). a %0 %L -> Squash a

  The constructor ``Squash`` requires a logical (``%L``) argument so that a
  programmatic bottom such as ``undefined :: Void`` cannot construct
  ``Squash Void``. The argument has usage ``%0`` because ``Squash a`` stores no
  bits at runtime. In ``case s of Squash x -> body``, ``body`` must have kind
  ``Prop`` and ``x`` enters scope at ``%0 %L``. The proposed ``%NC``
  operation ``choice`` selects some inhabitant of the carrier type. It
  supplies no rule that recovers the constructor argument from ``Squash x``.
* **Falsity (``FalseP``) and truth (``TrueP``).**
  ``FalseP :: Prop`` has zero constructors and supports elimination into any
  type via ``absurdP :: forall {r :: RuntimeRep} (a :: TYPE r). FalseP -> a``.
  ``TrueP :: Prop`` has one nullary constructor ``TrivialP :: TrueP``.
  Negation is defined as ``type NotP (p :: Prop) = p -> FalseP``.
* **Conjunction (``AndP``) and disjunction (``OrP``).**
  ``AndP :: Prop -> Prop -> Prop`` pairs two propositions via ``MkAndP``.
  ``OrP :: Prop -> Prop -> Prop`` forms proof-irrelevant disjunction via
  ``InlP`` and ``InrP``.
* **Weak existential (``ExistsP``).**
  ``ExistsP`` packages an erased witness ``x :: a`` with a proposition ``p x``
  without allowing projection of ``x`` into ``TYPE r``::

      type ExistsP :: forall {k :: Type} (a :: k). (a %U -> Prop) -> Prop
      data ExistsP a p where
        MkExistsP :: forall {k :: Type} (a :: k) (p :: a %U -> Prop) (x :: a).
                     p x -> ExistsP a p

  Unlike strong ``Sigma`` (``GHC.Sigma.Sigma``), ``ExistsP`` lives in ``Prop``
  even when ``a`` is a large universe ``U u``, without triggering the
  Hook--Howe paradox (Hook and Howe 1986).
* **Propositional equality (``EqP``).**
  ``EqP :: forall {k :: Type}. k -> k -> Prop`` is a wired-in single-constructor
  propositional equality::

      type EqP :: forall {k :: Type}. k -> k -> Prop
      data EqP x y where
        ReflP :: forall {k :: Type} (x :: k). EqP x x

  In Core, ``EqP x y`` lowers directly to a zero-bit nominal coercion witness
  (backed by ``x ~# y``). Matching ``ReflP`` binds a nominal ``CoVar``
  ``co :: x ~# y`` in the branch, enabling zero-cost casts in ``TYPE r``
  without evaluating any boxed witness. "Projection from equal propositions
  and types" below limits what the branch can derive from ``co``.

Definitional proof irrelevance
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Every type ``P :: Prop`` satisfies the definitional proof-irrelevance rule:

.. code-block:: text

    (Conv-PropIrrel)   G |- P :: Prop    G |- p :: P    G |- q :: P
                       --------------------------------------------
                       G |- p === q :: P

This rule is for proofs ``p`` and ``q``. It gives no conversion rule between
logically equivalent propositions. Before adding it to type comparison,
unification, or Core, specify a common congruence for all three:

1. **Type equality (``GHC.Core.TyCo.Compare``).**
   A comparison may skip the structure of two well-typed proof arguments
   once it establishes that their types are definitionally equal and have
   sort ``Prop``. This shortcut requires every permitted context to respect
   proof conversion, including family reduction.
2. **Deterministic ordering and type maps (``GHC.Core.TyCo.Compare``,
   ``GHC.Core.Map.Type``).**
   To maintain the invariant ``eqType t1 t2 ==> nonDetCmpType t1 t2 == EQ``,
   ``nonDetCmpType`` compares two ``Prop``-typed terms by comparing their types
   ``typeKind t1`` and ``typeKind t2`` only. ``TypeMap`` collapses any
   ``Prop``-typed key to a canonical ``PropKey (typeKind t)`` entry.
3. **Unification and matching (``GHC.Core.Unify``, ``GHC.Tc.Solver.Equality``).**
   The solver must establish definitional equality of the proposition types
   before it treats their proofs as equal. Proof irrelevance does not
   discharge a proof metavariable. Matching, apartness, and family equations
   must agree with conversion. Promoted constructors and coercion projections
   must also preserve it. For example, the following equations must be
   rejected because they distinguish two proofs of the same proposition::

       type family ObserveProof (p :: OrP TrueP TrueP) :: Type where
         ObserveProof (InlP TrivialP) = Bool
         ObserveProof (InrP TrivialP) = ()

   Congruence would equate both applications of ``ObserveProof``, while the
   equations give distinct results. Likewise, if promotion admits
   ``Squash True`` and ``Squash False`` as indices at ``Squash Bool``, proof
   irrelevance equates them. GHC must either forbid the promotion or
   prevent nominal projection of the erased witness from that equality.
   The exact restrictions on proof-indexed families and promoted
   constructor decomposition remain open. GHC Proposal #242 explains the
   nominal decomposition assumptions these restrictions must preserve.
4. **Core coercions (``GHC.Core.TyCo.Rep``).**
   ``PropIrrelProv`` is a candidate representation of proof conversion after
   those restrictions are specified. Core Lint must check that its endpoints
   are well-typed inhabitants of definitionally equal propositions and that
   the kind coercion witnesses that equality. Logical equivalence supplies
   neither kind equality nor a nominal coercion.

Projection from equal propositions and types
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

A match on ``ReflP`` gives a nominal equality. GHC can then project from it:
``D f ~# D g`` gives ``f ~# g`` for each datatype ``D``. The introduction of
Cockx and Devriese (2018) reports, citing Miquel, that injective type
constructors conflict with an impredicative universe of propositions. It
gives no proof. The following proof uses only the rules of this draft::

    data D (f :: U L0 -> Prop) :: U L0

    data R (a :: U L0) :: Prop where
      MkR :: forall (a :: U L0) (f :: U L0 -> Prop).
             EqP a (D f) -> NotP (f a) -> R a

    notR :: NotP (R (D R))
    notR r@(MkR ReflP n) = n r

    false :: FalseP
    false = notR (MkR ReflP notR)

In ``notR``, the match gives ``D R ~# D f``, and the projection gives
``R ~# f``. Thus ``n :: NotP (R (D R))`` applies to ``r``. No declaration
uses negative recursion, a classical axiom, or ``%NC``. ``R`` is impredicative
because it quantifies over ``f``, which is the purpose of ``Prop``.

Different projections give the same result. GHC accepts each of the
following variants with ``-dcore-lint`` when ``Type`` replaces ``Prop`` and
``U L0``. The test needs ``NOINLINE``, because the simplifier does not
terminate on these proofs.

* **The domain of a function type.** Replace ``D f`` with
  ``D f -> TrueP``.
* **The left part of an application.** Let
  ``data E f x = MkE (f x)``, and replace ``D f`` with ``E f ()``. The
  equality ``E R () ~# E f ()`` gives ``E R ~# E f`` through ``LRCo``. A cast
  then takes a proof of ``R a`` to a proof of ``f a``. Nothing projects ``f``.
* **A type family.** The equation ``Arg (D f) = f`` gives ``f ~# g`` by
  congruence, without a projection coercion.

The proof also has a form inside ``Prop``. Let
``data Tag (f :: Prop -> Prop) :: U L0``. The kind ``Prop -> Prop`` is in
``U L0``, so the universe rules permit the projection from ``Tag f`` to ``f``.
If ``Squash (Tag f)``, ``EqP (Tag f) (Tag f)``, or ``Tag f -> TrueP`` also had a
projection, each would be an injective map from ``Prop -> Prop`` to
``Prop``. ``forall (a :: Prop). f a`` is such a map if ``InstCo`` applies to an
equality between two quantified propositions.

Two rules are therefore necessary in ``%L`` and ``%NC`` code:

1. **Propositions.** An equality between two types of kind ``Prop`` has no
   projections. ``SelCo``, ``LRCo``, and ``InstCo`` do not apply to it. This
   includes constructors, function types, and quantified types. A type
   family equation can inspect the head constructor of a proposition, but it
   must have wildcards for the arguments. Apartness must not use the
   arguments.
2. **Types.** An equality between two types in ``U u`` has only the projections
   that "Projection from equal types" in ``stratified-types.rst`` permits.
   Without ``-XStratifiedTypes``, use the same rule with the two inferred
   levels, where ``Type`` is ``U L0``.

An equality between propositions remains usable. It casts a proof, and it
rewrites a complete proposition. The solver can still reduce a Wanted
``AndP p q ~# AndP p' q'`` to equalities between the parts, because
congruence gives the converse.

Strict elimination wall
~~~~~~~~~~~~~~~~~~~~~~~

Pattern matching or scrutinizing a term ``e :: P`` where ``P :: Prop`` is
permitted **only** when one of three conditions holds:

1. **Propositional target.** The result type ``R`` of the ``case`` expression
   or pattern match has kind ``Prop`` (``isPropKind (typeKind R)``).
2. **Empty proposition (0 constructors).** The head type constructor of ``P``
   is a ``Prop`` algebraic datatype with zero constructors (such as ``FalseP``
   or a user-defined empty ``Prop`` datatype). The match has zero alternatives
   (``EmptyCase``) and may return any ``R :: TYPE r`` or ``R :: CONSTRAINT r``.
3. **Single-constructor propositional equality (``EqP``).** The head type
   constructor of ``P`` is the wired-in ``EqP``. Matching ``ReflP`` binds a
   nominal ``CoVar`` ``x ~# y`` and may return any ``R :: TYPE r`` or
   ``R :: CONSTRAINT r``.

All other eliminations from ``Prop`` into ``TYPE r`` or ``CONSTRAINT r`` are
rejected at two stages:

* **Typechecker (``GHC.Tc.Gen.Match``).** ``tcMatchesCase``, ``tcGRHSs``, and
  equation pattern checking inspect the scrutinee kind before checking branch
  bodies. If the scrutinee has kind ``Prop``, the target kind is not ``Prop``,
  and the scrutinee is neither a 0-constructor ``Prop`` datatype nor ``EqP``,
  GHC reports a dedicated type error (proposed diagnostic ``TcRnPropElimWall``).
* **Core Lint (``GHC.Core.Lint``).** ``lintCoreExpr`` checks the identical
  three-clause condition on every Core ``Case`` whose scrutinee type has kind
  ``Prop``. This ensures Core plugins, desugaring, and Simplifier passes never
  synthesize an illegal elimination.

**Why this wall forbids inspecting a proof to produce data.**
Suppose ``OrP TrueP TrueP`` could eliminate into ``Bool`` via::

    bad :: OrP TrueP TrueP -> Bool
    bad (InlP TrivialP) = True
    bad (InrP TrivialP) = False

By definitional proof irrelevance, ``InlP TrivialP`` and ``InrP TrivialP`` are
definitionally equal inhabitants of ``OrP TrueP TrueP``. Applying ``bad`` to
both yields ``True === bad (InlP TrivialP) === bad (InrP TrivialP) === False``,
collapsing ``Bool`` and proving ``FalseP``. Similarly, eliminating
``ExistsP Nat (\_ -> TrueP)`` into ``Nat`` would equate distinct witnesses.
Herbelin (2005) gives a separate degeneration result for dependent sums and
equality with a classical control operator that has computation rules.

Restricting elimination into ``TYPE r`` to empty datatypes and ``EqP``
blocks those two examples. This is a fixed list of exceptions. Gilbert,
Cockx, Sozeau, and Tabareau (2019) give a more general criterion for
elimination. Consistency and canonicity for this draft also require the
conversion and coercion rules, totality, and the predicative universe rules.

Mandatory ``%0`` usage and zero-bit erasure
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Every ``Prop`` binder, field, and expression obeys two operational invariants:

1. **Mandatory ``%0`` usage.** A binder ``(p :: P)`` with ``P :: Prop`` is
   tracked at zero runtime multiplicity. Any function arrow ``P -> R`` carries
   zero runtime argument consumption for ``P``. A ``Prop`` value cannot appear
   in a runtime position that requires a non-zero bit pattern.
2. **Unconditional ``ZeroBitRep`` erasure.** ``GHC.Types.RepType.typePrimRep``
   returns ``[]`` for every type of kind ``Prop``, so ``isZeroBitTy`` returns
   ``True``. Consequently:

   * ``GHC.Stg.Unarise`` removes all ``Prop`` fields from data constructors. A
     refined pair ``Subset a p`` compiles to the exact heap layout of ``a``.
   * ``GHC.CoreToStg`` lowers every ``Prop`` term and ``Prop`` argument to a
     wired-in zero-width ``propToken# :: VoidRep`` placeholder (mirroring
     ``sizeTokenId`` in ``GHC.Builtin.WiredIn.Size`` and
     ``Note [Coercion tokens]`` in ``GHC.CoreToStg``).
   * A top-level ``Prop`` theorem emits no runtime closure allocation and takes
     zero argument registers at call sites.
   * Empty ``case`` on ``FalseP`` lowers to unreachable-branch code in STG
     (guaranteed unreachable in total ``%L`` code), and ``EqP`` elimination
     lowers to a zero-cost Core ``Cast`` with no scrutinee evaluation.

Totality enforcement
~~~~~~~~~~~~~~~~~~~~

If a programmatic bottom such as ``undefined :: FalseP`` could inhabit
``Prop``, then ``absurdP undefined :: a`` would inhabit every type and destroy
logical soundness. ``-XPropTypes`` therefore enforces totality on every
expression whose type has kind ``Prop``:

1. **Logical checking of ``Prop`` terms.** Whenever GHC checks a term ``e`` at
   expected type ``P :: Prop``, it requires ``e`` to pass the logical totality
   checks in ``GHC.Core.Termination`` and ``GHC.Tc.Gen.Totality``:

   * No ``undefined``, ``error``, ``patError``, ``IO``, ``unsafeCoerce#``,
     ``{-# TERMINATING #-}``, or ``{-# TRUSTED #-}`` assumptions may flow
     into a ``Prop`` proof term unless explicitly audited through a declared
     classical axiom or certified plugin hook.
   * Recursive proof functions returning a ``Prop`` type must terminate by
     structural descent or checked ``-XSizedTypes`` decrease.
   * Pattern matches inside ``Prop`` proofs must be exhaustive.
   * No unverified ``%P`` variable may supply a ``Prop`` inhabitant. A
     proposition *type* (for example ``EqP loop loop``) may mention a ``%P``
     term in its index positions at reflexivity, matching System DE (Liu and
     Weirich, ICFP 2023), while every *proof term* inhabiting ``Prop`` must
     be total.
2. **Interface propagation.** ``GHC.Iface.Syntax`` records ``Prop`` proof
   provenance (built-in total, classical axiom dependency, or named plugin
   certificate) in ``IfaceId`` so separate compilation preserves the trust
   boundary.

Opt-in classical axioms and plugin certificates
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``Prop`` is **intuitionistic by default**, matching Rocq's ``SProp`` and Lean
4's core ``Prop`` before importing ``Classical``. Constructive libraries can
rely on ``Prop`` without assuming excluded middle or extensionality.

1. **Opt-in ``Data.Prop.Classical`` module.** Programmers who want classical
   higher-order logic import ``Data.Prop.Classical``, which would expose these
   audited principles in ``Prop``::

       lem     :: forall (p :: Prop). OrP p (NotP p)
       dne     :: forall (p :: Prop). NotP (NotP p) -> p
       acProp  :: forall (a :: Type) (b :: a %U -> Type)
                         (r :: forall (x :: a) -> b x %U -> Prop).
                  (forall (x :: a). ExistsP (b x) (r x))
               -> ExistsP (foreach (x :: a) -> b x) (\f -> forall (x :: a). r x (f x))

   Their results live in ``Prop``. The elimination wall disallows direct
   extraction of a branch or witness into executable data. Any use of
   classical evidence through ``EqP`` also needs a sound coercion argument.
   Using ``Data.Prop.Classical`` records classical-axiom provenance on the
   module's ``TotalityAssumptions`` so ``-Wclassical-axioms`` can audit it.

   Propositional equivalence must remain distinct from nominal FC equality.
   As a regression example, consider the constant maps from ``Squash Bool``
   to ``Squash ()`` returning ``Squash ()``, and from ``Squash ()`` to
   ``Squash Bool`` returning ``Squash False``. Giving these maps to a hypothetical
   ``propExt`` that returns ``EqP (Squash Bool) (Squash ())`` would let an
   ``EqP`` match bind ``Squash Bool ~# Squash ()``. Nominal TyCon projection
   would then yield ``Bool ~# ()``. Erasure cannot make this cast sound.
   The projection rules above reject this step. They are not sufficient for
   ``propExt``, because GHC also treats different constructors as apart. A
   ``propExt`` proof of ``EqP TrueP (AndP TrueP TrueP)`` would thus make its
   branch inaccessible, and an empty match would prove ``FalseP``.
   Retain the implications as logical evidence. An unrestricted
   ``propExt`` or pointwise ``funExt`` that yields nominal ``EqP`` is outside
   this draft. Any future extensional equality needs its own elimination
   and compatibility rules.

2. **External solver plugin certificates.** Typechecker plugins in
   ``dependent-plugins``—specifically ``dependent-refined`` (Z3 SMT
   refinements), ``dependent-eqsat`` (equality saturation),
   ``dependent-proof-search``, and ``dependent-obs-eq``—can discharge ``Prop``
   obligations directly through a ``TcPlugin`` / ``PropCheckPlugin`` hook.
   When a plugin discharges a goal ``P :: Prop``, GHC elaborates a wired-in
   zero-bit certificate ``propCert# @P "plugin-name"`` that erases to
   ``propToken#`` in ``CoreToStg`` and records the plugin's name in
   ``TotalityProvenance`` (``PluginTotalityProv``) for auditability.
   Plugin provenance alone does not justify a nominal coercion. Any
   certificate used to eliminate ``EqP`` must establish the same nominal
   equality required of other FC evidence.

Proposed Library Change Specification
-------------------------------------

Expose the core primitives from ``GHC.Internal.Prop`` (re-exported by
``Data.Prop`` in ``base`` / ``ghc-experimental``)::

    module Data.Prop
      ( Prop
      , Squash (..)
      , squash
      , unsquashP
      , FalseP
      , absurdP
      , TrueP (..)
      , NotP
      , AndP (..)
      , fstP
      , sndP
      , OrP (..)
      , orElimP
      , ExistsP (..)
      , existsElimP
      , EqP (..)
      , symP
      , transP
      , congP
      , substP
      , Subset (..)
      ) where

    type Prop :: Type

    type Squash :: forall {r :: RuntimeRep}. TYPE r -> Prop
    data Squash a where
      Squash :: forall {r :: RuntimeRep} (a :: TYPE r). a %0 %L -> Squash a

    squash :: forall {r :: RuntimeRep} (a :: TYPE r). a %0 %L -> Squash a
    unsquashP :: forall {r :: RuntimeRep} (a :: TYPE r) (p :: Prop).
                 (a %0 %L -> p) -> Squash a -> p

    type FalseP :: Prop
    data FalseP

    absurdP :: forall {r :: RuntimeRep} (a :: TYPE r). FalseP -> a

    type TrueP :: Prop
    data TrueP where
      TrivialP :: TrueP

    type NotP :: Prop -> Prop
    type NotP p = p -> FalseP

    type AndP :: Prop -> Prop -> Prop
    data AndP p q where
      MkAndP :: p -> q -> AndP p q

    fstP :: forall (p :: Prop) (q :: Prop). AndP p q -> p
    sndP :: forall (p :: Prop) (q :: Prop). AndP p q -> q

    type OrP :: Prop -> Prop -> Prop
    data OrP p q where
      InlP :: p -> OrP p q
      InrP :: q -> OrP p q

    orElimP :: forall (p :: Prop) (q :: Prop) (r :: Prop).
               (p -> r) -> (q -> r) -> OrP p q -> r

    type ExistsP :: forall {k :: Type} (a :: k). (a %U -> Prop) -> Prop
    data ExistsP a p where
      MkExistsP :: forall {k :: Type} (a :: k) (p :: a %U -> Prop) (x :: a).
                   p x -> ExistsP a p

    existsElimP :: forall {k :: Type} (a :: k) (p :: a %U -> Prop) (r :: Prop).
                   (forall (x :: a). p x -> r) -> ExistsP a p -> r

    type EqP :: forall {k :: Type}. k -> k -> Prop
    data EqP x y where
      ReflP :: forall {k :: Type} (x :: k). EqP x x

    symP   :: forall {k :: Type} (x :: k) (y :: k). EqP x y -> EqP y x
    transP :: forall {k :: Type} (x :: k) (y :: k) (z :: k).
              EqP x y -> EqP y z -> EqP x z
    congP  :: forall {k1 :: Type} {k2 :: Type} (f :: k1 %U -> k2) (x :: k1) (y :: k1).
              EqP x y -> EqP (f x) (f y)
    substP :: forall {k :: Type} {r :: RuntimeRep} (p :: k %U -> TYPE r) (x :: k) (y :: k).
              EqP x y -> p x -> p y

    -- | Zero-overhead refinement pair: runtime layout equals @a@.
    data Subset (a :: Type) (p :: a %U -> Prop) where
      MkSubset :: forall (a :: Type) (p :: a %U -> Prop).
                  foreach (x :: a) -> p x -> Subset a p

Expose opt-in classical axioms from ``Data.Prop.Classical``::

    module Data.Prop.Classical
      ( lem
      , dne
      , acProp
      ) where

Examples
--------

Example 1: Zero-overhead ``Subset`` and definitional proof irrelevance::

    {-# LANGUAGE DependentTypes, LogicalTypes, PropTypes #-}

    import Data.Prop

    type LtP :: Nat -> Nat -> Prop
    data LtP k n where
      LtPZ :: forall (m :: Nat). LtP Zero (Succ m)
      LtPS :: forall (k :: Nat) (m :: Nat). LtP k m -> LtP (Succ k) (Succ m)

    -- | Bounded natural number; runtime representation is a single Nat word.
    type Fin (n :: Nat) = Subset Nat (\k -> LtP k n)

    -- | Two distinct derivations of LtP k n yield definitionally equal Fin values.
    finIrrel :: forall (n :: Nat) (k :: Nat) (p :: LtP k n) (q :: LtP k n).
                EqP (MkSubset k p :: Fin n) (MkSubset k q :: Fin n)
    finIrrel = ReflP

    -- | Indexed lookup requires no proof-transport cast when p /= q syntactically.
    sameSlot :: forall (n :: Nat) (k :: Nat) (p :: LtP k n) (q :: LtP k n)
                       (f :: Fin n %U -> Type).
                f (MkSubset k p) -> f (MkSubset k q)
    sameSlot x = x

In ``sameSlot``, GHC equates ``MkSubset k p`` and ``MkSubset k q`` directly in
``eqType`` because ``p`` and ``q`` share the type ``LtP k n :: Prop``. At
runtime, ``MkSubset`` stores only ``k`` because ``LtP k n`` has ``ZeroBitRep``.

Example 2: Elimination wall in action (accepted vs. rejected matches)::

    {-# LANGUAGE DependentTypes, LogicalTypes, PropTypes #-}

    import Data.Prop

    -- ACCEPTED: Prop -> Prop elimination (orElimP).
    orComm :: forall (p :: Prop) (q :: Prop). OrP p q -> OrP q p
    orComm (InlP hp) = InrP hp
    orComm (InrP hq) = InlP hq

    -- ACCEPTED: 0-constructor Prop -> Type elimination.
    fromFalse :: FalseP -> Int
    fromFalse p = case p of {}

    -- ACCEPTED: EqP -> Type elimination (lowers to zero-bit Core coercion).
    castVec :: forall (a :: Type) (m :: Nat) (n :: Nat).
               EqP m n -> Vec a m -> Vec a n
    castVec ReflP xs = xs

    -- REJECTED (TcRnPropElimWall): OrP -> Bool violates the elimination wall.
    -- badOr :: OrP TrueP TrueP -> Bool
    -- badOr (InlP TrivialP) = True
    -- badOr (InrP TrivialP) = False

    -- REJECTED (TcRnPropElimWall): ExistsP -> Nat extracts a witness into Type.
    -- badExists :: ExistsP Nat (\_ -> TrueP) -> Nat
    -- badExists (MkExistsP @n _) = n

Example 3: Classical axioms and SMT/plugin-discharged ``Prop`` refinements::

    {-# LANGUAGE DependentTypes, EmptyCase, LogicalTypes, PropTypes #-}

    import Data.Prop
    import Data.Prop.Classical (lem)

    -- | Prove Peirce's law in Prop using excluded middle.
    peirceP :: forall (p :: Prop) (q :: Prop). ((p -> q) -> p) -> p
    peirceP f = case lem @p of
      InlP hp  -> hp
      InrP hnp -> f (\hp -> case hnp hp of {})

    -- | Zero-cost bounds proof discharged by a solver plugin such as dependent-refined.
    -- At runtime, readSafe compiles to the bare unchecked array read.
    readSafe :: forall (n :: Nat) a.
                Arr n a -> foreach (i :: Nat) -> LtP i n -> a
    readSafe arr i _proof = unsafeIndexArr arr i

Effect and Interactions
-----------------------

* **Logical modality (``-XLogicalTypes``, ``-XLogical``).** Every ``Prop``
  inhabitant is checked in the logical totality fragment. ``ModeP`` bottoms
  cannot enter ``Prop``, whereas ``%L`` functions can take and return ``Prop``
  proofs freely.
* **Universe stratification (``-XStratifiedTypes``).** ``Prop`` occupies the
  base of the stratified hierarchy (``Prop :: U L0``) and is impredicative:
  quantifying over ``a :: U u`` into ``Prop`` stays in ``Prop``.
* **Non-computable classical mode (``-XNonComputableTypes``).** Under ``%NC``,
  ``choice :: forall (u :: Level) (a :: U u). Squash a %NC -> a`` enables
  non-computable extraction from ``Squash`` into ``%NC`` without relaxing the
  elimination wall for ``%L`` or ``%P``.
* **Sized types (``-XSizedTypes``).** ``Size`` and ``ExtSize`` remain distinct
  from ``Prop``. Proof irrelevance never equates distinct ``Size`` indices
  (preserving Wall 5 of ``sized-types.rst`` and blocking Agda issue #2820).
  Recursive proof functions returning ``Prop`` can use ``-XSizedTypes`` to
  discharge termination and productivity obligations.
* **Linear types (``-XLinearTypes``).** ``Prop`` arguments always have usage
  ``%0``. A linear function ``a %1 -> p -> b`` (with ``p :: Prop``) consumes
  ``a`` linearly and erases ``p`` completely.
* **Pattern-match coverage (PMC).** A ``Given`` ``FalseP`` inhabitant or an
  impossible ``EqP`` equality (such as ``EqP True False``) marks a branch
  inaccessible in ``GHC.HsToCore.Pmc.Solver``.
* **``seq``, ``Typeable``, and ``Coercible``.** All three are parameterized by
  ``TYPE r`` (or ``Type``), so none apply to ``Prop``-kinded types. Calling
  ``seq p x`` for ``p :: P :: Prop`` is a kind error.
* **Separate compilation.** Interfaces serialize ``Prop`` datatype flags and
  proof provenance. A client with provider source hidden still gets
  definitional proof irrelevance and full elimination-wall checking.

Core, System FC, Interface, and Codegen Design
----------------------------------------------

``-XPropTypes`` integrates into GHC Core and STG with minimal AST additions:

1. **Three-way sort classification (``GHC.Types.Basic``, ``GHC.Core.Type``).**
   Extend ``TypeOrConstraint`` (currently ``TypeLike | ConstraintLike``) with
   ``PropLike`` (or introduce a 3-constructor enum ``SortClass = TypeLike | ConstraintLike | PropLike``).
   Update ``sORTKind_maybe`` in ``GHC.Core.Type`` to recognize ``propTyConKey``
   and return ``Just (PropLike, zeroBitRepTy)``. Keep fast shortcuts for
   ``Type`` and ``Constraint`` so ordinary Haskell incurs zero extra allocation.
2. **Function arrow flags (``GHC.Types.Var``).**
   Extend ``FunTyFlag`` so ``FunTy`` caches ``PropLike`` endpoints without
   calling ``typeKind`` repeatedly, preserving ``FTF_T_T``, ``FTF_T_C``,
   ``FTF_C_T``, ``FTF_C_C``, and ``FTF_Logical`` unchanged.
3. **Definitional irrelevance and Core coercions (``GHC.Core.TyCo.Compare``,
   ``GHC.Core.TyCo.Rep``, ``GHC.Core.Unify``).**
   Subject to the congruence restrictions above, use proof conversion
   consistently in ``eqType``, ``tcEqType``, ``nonDetCmpType``, ``TypeMap``,
   and ``tcUnifyTy``. A candidate ``PropIrrelProv`` coercion can witness
   conversion between proofs of the same proposition.
4. **Core Lint (``GHC.Core.Lint``).**
   Verify five invariants in ``GHC.Core.Lint``:

   * Every ``Case`` scrutinizing a ``Prop`` type satisfies the three-clause
     elimination wall.
   * Every ``PropIrrelProv`` coercion relates two well-typed terms of the same
     ``Prop`` type.
   * Every ``EqP`` elimination lowers to a valid nominal coercion.
   * No ``SelCo``, ``LRCo``, or ``InstCo`` in a ``%L`` or ``%NC`` binding
     projects from an equality between two types of kind ``Prop``.
     ``isInjectiveTyCon`` must not accept a ``Prop`` datatype there.
   * No ``Prop`` type instantiates a ``TYPE r`` or ``CONSTRAINT r`` kind
     variable.
5. **Lowering and erasure (``GHC.Types.RepType``, ``GHC.CoreToStg``,
   ``GHC.Stg.Unarise``).**
   ``typePrimRep`` maps ``Prop`` types to ``[]`` (``isZeroBitTy == True``).
   ``GHC.Stg.Unarise`` drops all ``Prop`` fields from constructor layouts.
   ``GHC.CoreToStg`` rewrites ``Prop`` binders, applications, and ``propCert#``
   calls to ``propToken# :: VoidRep`` (following ``sizeTokenId``) and erases
   ``EqP`` casts.
6. **Interface serialization (``GHC.Iface.Syntax``, ``GHC.Iface.Type``,
   ``GHC.Settings.Constants``).**

   * Record ``ifIsProp :: !Bool`` on ``IfaceData`` (folded into the compact
     header tag alongside ``ifFixpoint`` so ordinary datatypes add zero bytes).
   * Serialize ``PropIrrelProv`` in ``IfaceCoercion`` and new ``FunTyFlag``
     tags in ``IfaceType`` with a coordinated ``hiVersion`` bump in
     ``GHC.Settings.Constants``.
   * Record classical-axiom and plugin-certificate provenance on ``IfaceId``
     via ``TotalityAssumptions`` and ``TotalityProvenance``.

The implementation adds the following GHC Note to ``compiler/GHC/Core/Lint.hs``::

    {- Note [Proof-irrelevant Prop sort and elimination wall]
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    Prop :: Type is a third term-classifying sort alongside TYPE r and
    CONSTRAINT r. Every type P :: Prop has fixed representation ZeroBitRep
    (typePrimRep P == []) and zero runtime usage (%0).

    The proposed soundness argument requires these invariants:
      1. Definitional irrelevance: GHC.Core.TyCo.Compare.eqType, nonDetCmpType,
         TypeMap, and GHC.Core.Unify treat any two terms of the same Prop type
         as definitionally equal. Families and projections preserve this
         conversion. PropIrrelProv supplies no nominal equality between
         propositions from an implication in each direction.
      2. Elimination wall: GHC.Tc.Gen.Match and GHC.Core.Lint permit a Case on
         e :: P (with P :: Prop) ONLY when (a) the Case result has kind Prop,
         (b) P is a 0-constructor Prop datatype, or (c) P is wired-in EqP.
      3. Totality: GHC.Core.Termination and GHC.Tc.Gen.Totality reject ModeP
         bottoms, non-positive Prop datatypes, and unverified recursion in Prop.
      4. Erasure: GHC.Stg.Unarise drops Prop constructor fields and
         GHC.CoreToStg lowers all Prop terms to propToken# :: VoidRep.
      5. No projection: an equality between two types of kind Prop gives no
         equality between their parts. An injective map from Prop -> Prop
         to Prop proves FalseP.
    -}

Metatheory and ``dependent-haskell-core`` Mechanization Plan
------------------------------------------------------------

Adjoint-logic and hyperdoctrine metatheory
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

These results motivate the design. A model for the proposed compiler sort
must interpret its formation, conversion, and elimination rules together:

1. **Programs and classical proofs at separate modes (``v >= c >= d``).**
   ``Data.Logic.Adjoint.HOL.Dependent`` in ``dependent-math`` formalizes a
   calculus with three modes. The modes have an involution ``v̄ = d``,
   ``c̄ = c``, ``d̄ = v`` and the structural rules ``σ(v) = σ(c) = {W, C}``
   (weakening and contraction) and ``σ(d) = ∅``:

   * Mode ``v`` has the programs and their data (GHC's ``ModeL`` /
     ``TYPE r``).
   * Mode ``c`` has the classical propositions and their proofs. Weakening
     applies on both sides of a sequent at ``c``. From this,
     ``holCProofIrrel`` relates each two derivations of one sequent by cut
     reduction steps. In this draft, proof irrelevance is a conversion rule.
   * Mode ``d`` has the hypotheses that stand for programs.
   * In a sequent with a conclusion at ``v``, each hypothesis is at ``d``
     (``lemma92ForcedShape``). So a program cannot use a proof at ``c``.
     This corresponds to the elimination wall. ``holNoHerbelinCollapse``
     shows that the calculus does not equate ``True`` and ``False``, also
     with excluded middle and an ``epsilon`` operator at ``c``.

   This correspondence has three limits:

   * The logic at ``c`` is classical. It corresponds to ``Prop`` with
     ``Data.Prop.Classical``. ``Prop`` without those axioms is
     intuitionistic.
   * The two exceptions of the elimination wall, empty propositions and
     ``EqP``, have no counterpart from ``c`` to ``v``. They need a separate
     justification.
   * The calculus has Booleans as its only data. It has no quantification
     over propositions and no inductive types. So it does not model the
     impredicative rule for ``forall`` or the ``data`` declarations of this
     draft.
2. **Lafont's critical pair.**
   Appendix B.1 of *Proofs and Types* exhibits a cut with weakened premises
   that reduces to either of two classical proofs of the same conclusion.
   The library formalizes this as an explicit proof-equivalence relation,
   for each mode with weakening on both sides.
   The compiler's definitional conversion rule is a separate obligation.
3. **Tripos and hyperdoctrine bridge.**
   Tripos theory (Hyland, Johnstone, and Pitts 1980) gives conditions for
   a model of higher-order logic. A model of this draft must exhibit the
   predicate fibers, generic predicate, and quantifier adjoints over a
   predicative base. The library's tripos bridge packages an existing
   tripos and a nucleus. It does not interpret the proposed GHC sort.
4. **Erasure and totality.**
   Erasure of a proof discards it. In the model of sets and relations,
   composition with a relation respects weakening exactly when the relation
   is total. This is a second reason for the totality rules above, besides
   consistency: it is not safe to erase a proof that is not total. The
   corresponding statement for Core remains a proof obligation.

``dependent-haskell-core`` mechanization plan
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The mechanization in ``dependent-haskell-core`` extends the existing verified
kernel (``DHCore.Dep.*``) and standalone logical soundness model
(``DHCore.Dep.Logical.*``) in five steps:

1. **Kernel syntax (``DHCore.Dep.Syntax``).**
   Add ``KProp`` to ``Kind``; add ``TSquash``, ``TPropData``, and ``TEqP`` to
   ``Ty``; add ``ESquash``, ``EAbsurdP``, and ``EEqPElim`` to ``Expr``; add
   ``CoPropIrrel`` to ``Co``. Preserve existing de Bruijn shifting and
   substitution commutation laws (``shiftTy``, ``substTy``, ``instTy``).
2. **Typing and elimination wall (``DHCore.Dep.Typing``,
   ``DHCore.Dep.Logical.Typing``).**
   Extend ``HasKind``, ``HasType``, and ``LogicalHasType`` with impredicative
   quantification into ``KProp``, ``Squash`` introduction from ``ModeL``, and
   the three-clause elimination wall on ``Prop`` scrutinees. Add a dedicated
   module ``DHCore.Dep.Prop.ElimWall`` proving that ``OrP`` and ``ExistsP``
   cannot eliminate into ``Bool`` or ``Nat`` and that ``True /= False`` holds.
   Remove the projection coercions at ``KProp`` from the logical judgment. Add
   each derivation in "Projection from equal propositions and types" as a
   negative test.
3. **Definitional proof irrelevance (``DHCore.Dep.Prop.Irrel``).**
   Formalize the irrelevance conversion rule ``CoPropIrrel`` and prove
   preservation, substitution, and confluence of conversion in the presence of
   ``CoPropIrrel`` (following Gilbert, Cockx, Sozeau, and Tabareau, POPL 2019).
4. **Erasure simulation (``DHCore.Dep.Prop.Erasure``).**
   Extend ``DHCore.Dep.Erase`` and ``DHCore.Dep.EraseThm.CallByNeed`` to erase
   all ``KProp`` terms to a zero-bit unit hole and prove forward simulation and
   call-by-need adequacy with ``Prop`` fields dropped from constructors.
5. **Logical consistency and importer support (``DHCore.Dep.Prop.Soundness``,
   ``DHCore.DepImport``, ``DHCoreHost.OHS``).**
   Extend ``DHCore.Dep.Logical.NbE`` and ``DHCore.Dep.Logical.Consistency``
   with a proof-irrelevant realizability interpretation of ``KProp`` where
   ``FalseP`` denotes the empty set, establishing uninhabitedness of ``FalseP``
   and ``DVoid`` together. Update ``DHCore.DepImport`` and ``DHCoreHost.OHS``
   so GHC Core modules using ``-XPropTypes`` import into ``DHCore`` and
   serialize to ``.ohs``.

Implementation Plan
-------------------

Development proceeds in four incremental stages, each verified with
``-dcore-lint``, STG Lint, Cmm Lint at ``-O0`` and ``-O2``, and the full GHC
testsuite:

1. **Stage 1: Wired-in ``Prop`` sort, erasure, and elimination wall.**
   Add ``-XPropTypes``, ``Prop``, ``TypeOrConstraint`` / ``SortClass`` support
   in ``GHC.Core.Type``, ``data ... :: Prop`` parsing and kind checking,
   strict positivity checks, the three-clause elimination wall in
   ``GHC.Tc.Gen.Match`` and ``GHC.Core.Lint``, and ``ZeroBitRep`` /
   ``propToken#`` lowering in ``GHC.CoreToStg`` and ``GHC.Stg.Unarise``.
   Implement ``Squash``, ``FalseP``, ``TrueP``, ``AndP``, ``OrP``, ``ExistsP``,
   and ``EqP`` in ``GHC.Internal.Prop`` and ``Data.Prop``. Restrict projections
   before ``EqP`` can bind a coercion, and add each derivation above as a
   ``should_fail`` test.
2. **Stage 2: Definitional proof irrelevance.**
   Specify congruence for proof indices and check the regression examples
   above before implementing short-circuiting in ``GHC.Core.TyCo.Compare``
   (``eqType``, ``tcEqType``, ``nonDetCmpType``), ``GHC.Core.Map.Type``,
   ``GHC.Core.Unify``, and ``GHC.Tc.Solver.Equality``. Add ``PropIrrelProv``
   to ``UnivCoProvenance`` and check it in Core Lint. Add positive tests for
   ``Fin`` / ``Subset`` irrelevance and negative tests confirming ``Size``
   indices remain nominal.
3. **Stage 3: Totality enforcement and interface provenance.**
   Wire ``GHC.Core.Termination`` and ``GHC.Tc.Gen.Totality`` so ``ModeP``
   bottoms, partial matches, and non-positive declarations cannot inhabit
   ``Prop``. Serialize ``ifIsProp``, ``PropIrrelProv``, and proof provenance in
   ``GHC.Iface.Syntax`` with a coordinated ``hiVersion`` bump.
4. **Stage 4: ``Data.Prop.Classical`` and plugin certificate hook.**
   Add ``Data.Prop.Classical`` (``lem``, ``dne``, ``acProp``) with
   ``-Wclassical-axioms`` provenance tracking, and expose the
   ``PropCheckPlugin`` hook for ``dependent-refined``, ``dependent-eqsat``,
   ``dependent-proof-search``, and ``dependent-obs-eq``.

Costs, Drawbacks, and Backward Compatibility
--------------------------------------------

* **Sort classification overhead.** Extending ``TypeOrConstraint`` from two
  constructors to three touches hot paths in ``GHC.Core.Type`` and
  ``GHC.Core.TyCo.Compare``. Keeping fast key checks for ``Type`` and
  ``Constraint`` avoids regressions when ``-XPropTypes`` is off.
* **No subsingleton elimination beyond ``FalseP`` and ``EqP``.** Users cannot
  pattern-match an accessibility predicate ``Acc :: a -> Prop`` directly into
  ``Type`` to drive recursion. In this compiler, ``-XSizedTypes`` provides
  compositional well-founded recursion directly without requiring ``Acc``
  elimination from ``Prop``.
* **Backward compatibility.** Modules that do not enable ``-XPropTypes`` are
  unaffected. Existing ``Type``, ``Constraint``, ``TYPE r``, and
  ``CONSTRAINT r`` code compiles with unchanged Core and unchanged heap layout.
  Upgrading the interface format requires one coordinated ``hiVersion`` bump.

Alternatives and Unresolved Questions
-------------------------------------

Alternatives
~~~~~~~~~~~~

* **Lean 4 subsingleton elimination (rejected for MVP).**
  Lean 4 allows eliminating any single-constructor ``Prop`` datatype whose
  fields are all in ``Prop`` (including ``Acc``) into ``Type``. Supporting
  general subsingleton elimination requires checking index dependencies and
  recursive accessibility computation rules in Core. Restricting elimination
  into ``TYPE r`` to 0-constructor types and ``EqP`` limits the
  proposed Core Lint and ``CoreToStg`` obligations.
* **Irrelevant binder modifier ``%Irr`` instead of a ``Prop`` sort (rejected).**
  A binder modifier does not establish impredicative quantification, does not
  prevent ``seq`` or ``Typeable`` on proof types, and does not propagate
  definitional irrelevance uniformly through datatype fields and GADT indices.
* **Representing propositions as ``CONSTRAINT ZeroBitRep`` (rejected).**
  ``Constraint`` couples types to global typeclass instance resolution and
  lacks user-defined inductive constructors and definitional proof irrelevance.

Unresolved questions
~~~~~~~~~~~~~~~~~~~~

1. **Interaction of ``EqP`` with ``(:~:)`` and ``(~#)``.** Should GHC provide
   explicit zero-cost conversion functions between ``EqP x y`` and primitive
   ``(x ~# y)`` (and boxed ``x :~: y`` under ``%L``), or keep ``EqP`` as the
   canonical erased logical equality in ``Data.Prop``?
2. **``Prop`` in class methods and associated types.** Should typeclasses allow
   ``Prop``-kinded associated data or superclass law fields (for example,
   verified ``Functor`` and ``Monad`` laws stored directly inside class
   dictionaries at zero runtime cost)?
3. **``PropIrrelProv`` vs. extending ``ProofIrrelProv``.** Should ``Prop``
   irrelevance reuse ``ProofIrrelProv`` in ``UnivCoProvenance`` or occupy a
   distinct constructor so Core dumps distinguish coercion irrelevance from
   ``Prop`` term irrelevance?

References
----------

* Gaëtan Gilbert, Jesper Cockx, Matthieu Sozeau, and Nicolas Tabareau,
  *Definitional Proof-Irrelevance without K*, PACMPL 3(POPL):3, pp. 1–28,
  2019.
* Jesper Cockx and Dominique Devriese, *Proof-relevant unification: Dependent
  pattern matching with only the axioms of your type theory*, Journal of
  Functional Programming 28:e12, 2018.
* Mario Carneiro, *The Type Theory of Lean*, Master's thesis, Carnegie Mellon
  University, 2019.
* Hugo Herbelin, *On the Degeneracy of Σ-Types in Presence of Computational
  Classical Logic*, TLCA 2005, LNCS 3461, pp. 209–220, 2005.
* Jean-Yves Girard, Paul Taylor, and Yves Lafont,
  `Proofs and Types <https://www.paultaylor.eu/stable/Proofs%252BTypes.html>`_,
  Cambridge University Press, 1989, Appendix B.1.
* J. M. E. Hyland, P. T. Johnstone, and A. M. Pitts, *Tripos Theory*,
  Mathematical Proceedings of the Cambridge Philosophical Society
  88(2):205–231, 1980.
* Andrew M. Pitts, *The Theory of Triposes*, PhD thesis, University of
  Cambridge, 1981.
* James G. Hook and Douglas J. Howe, *Impredicative Strong Existential
  Equivalent to Type:Type*, Technical Report TR 86-760, Cornell University,
  1986.
* Jason Reed, *A Judgmental Deconstruction of Modal Logic*, Technical Report,
  Carnegie Mellon University, 2009.
* Daniel R. Licata, Michael Shulman, and Mitchell Riley, *A Fibrational
  Framework for Substructural and Modal Logics*, FSCD 2017, LIPIcs 84:25,
  2017.
* Klaas Pruiksma and Frank Pfenning, *A Message-Passing Interpretation of
  Adjoint Logic*, Journal of Logical and Algebraic Methods in Programming
  120:100637, 2021.
* Yiyun Liu and Stephanie Weirich, *Dependently-Typed Programming with Logical
  Equality Reflection* (System DE), PACMPL 7(ICFP):202, 2023.
* GHC Proposals: `#242 (Unsaturated Type Families) <https://ghc-proposals.readthedocs.io/en/latest/proposals/0242-unsaturated-type-families.html>`_,
  `#370 (Modifiers) <https://ghc-proposals.readthedocs.io/en/latest/proposals/0370-modifiers.html>`_,
  `#378 (Dependent Type Design) <https://ghc-proposals.readthedocs.io/en/latest/proposals/0378-dependent-type-design.html>`_,
  and local drafts ``specs/logical-equality.rst``, ``specs/sized-types.rst``,
  ``specs/stratified-types.rst``, and ``specs/noncomputable-types.rst``.

Non-computable classical mode for Haskell
=========================================

.. highlight:: haskell
.. header:: Local proposal draft for the experimental dependent Haskell compiler.
.. sectnum::

.. note::

   **UNFINISHED**. GHC does not implement this proposal.

   **TODO** Prove that evaluation of an extracted logical term preserves
   its result when a boxed ``%NC`` witness changes. Check that the proof
   covers nested case expressions.

   See ``DHCore.Dep.NonComputable.BoxErasure`` and
   ``DHCore.Dep.Prop.Elimination`` in ``dependent-haskell-core`` for models
   of extraction and erasure.

.. contents::

Introduce ``-XNonComputableTypes``. This extension adds ``NonComputable``
(short modifier ``%NC``) to ``GHC.Internal.Types.TerminationMode``, completing
a four-mode lattice indexed by soundness and executability alongside ``%L``
(``Logical``), ``%P`` (``Programmatic``), and ``Prop`` (``-XPropTypes``).
Inside ``%NC``, mathematicians can invoke ``choice :: forall (u :: Level) (a :: U u). Squash a %NC -> a``
to construct classical objects such as Hilbert's ``epsilon`` operator, Zorn's
Lemma elements, and Hamel bases. A strict execution wall in the typechecker,
Core Lint, and ``GHC.CoreToStg`` must reject computational dependence on
``%NC`` in ``%L`` or ``%P``. Code generation must omit ``%NC`` bindings.
A strict soundness wall continues to block ``%P`` bottoms from entering
``%L``, ``%NC``, or ``Prop``. This proposal also includes a companion
ergonomic fix changing ``Matchability`` in ``GHC.Internal.Types`` to a
``type data`` declaration (GHC Proposals #106 and #370) so users can write
``%Matchable`` and ``%Unmatchable`` without promotion ticks.

Motivation
----------

``-XLogicalTypes`` (``%L``) and ``-XPropTypes`` (``Prop``) support constructive
programming and classical proof-irrelevant logic, respectively. Even when
``Data.Prop.Classical`` provides ``lem``, ``dne``, and ``acProp`` inside
``Prop``, the ``Prop`` elimination wall forbids extracting a computational
value (such as a ``Bool``, a maximal element, or a vector-space basis) from
``OrP``, ``ExistsP``, or ``Squash``.

That restriction is essential for executable code: ``%L`` functions compile to
native machine code (``-O2``), WebAssembly, SIMD/AVX-512 kernels, and
interaction-net/GPU backends, where a non-constructive choice axiom has no
runtime reduction rule. However, large areas of classical mathematics require
defining total mathematical *objects* using the Axiom of Choice—not merely
proving their existence in ``Prop``:

1. **Classical decidability of arbitrary propositions.**
   Defining a characteristic function ``propDecidable :: Prop %NC -> Bool``
   (or a piecewise function branching on an undecidable proposition ``p``)
   requires extracting a Boolean decision from ``lem @p``.
2. **Hilbert's ``epsilon`` operator.**
   Selecting a witness ``epsilon h p :: a`` satisfying
   ``ExistsP a p -> p (epsilon h p)`` is standard across real analysis,
   topology, and algebra.
3. **Zorn's Lemma returning a maximal element.**
   A theorem in ``Prop`` proves ``ExistsP a (\m -> Maximal m)``, which suffices
   to prove another ``Prop`` theorem. Naming the maximal element ``zornMax`` as
   an object of type ``a`` and indexing subsequent definitions by ``zornMax``
   requires extracting the element out of ``ExistsP`` / ``Squash``.
4. **Hamel bases and algebraic closures.**
   Constructing a Hamel basis of an arbitrary vector space over a field—along
   with its coordinate functional—requires invoking Zorn's Lemma to produce a
   basis object and proving its linear-independence and spanning laws in
   ``Prop``.

Lean 4 allows definitions that depend computationally on ``Classical.choice``
to be marked ``noncomputable`` and used in specifications and proofs.
``-XNonComputableTypes`` proposes an explicit mode judgment and a separate
erasure proof for Dependent Haskell.

The four-mode lattice
~~~~~~~~~~~~~~~~~~~~~

Combining ``-XLogicalTypes``, ``-XPropTypes``, and ``-XNonComputableTypes``
completes the four-mode ``(soundness × executability)`` lattice:

+-------------------+---------------+---------------+-------------------------------------------------+
| Mode / Sort       | Sound / Total | Executable    | Role                                            |
+===================+===============+===============+=================================================+
| ``%L`` (Logical)  | Yes           | Yes           | Constructive total core (``-O2``, Wasm,         |
|                   |               |               | AVX-512, GPU / interaction-net codegen)         |
+-------------------+---------------+---------------+-------------------------------------------------+
| ``%P``            | No (partial)  | Yes           | Ordinary Haskell (general recursion,            |
| (Programmatic)    |               |               | ``IO``, exceptions, ``Type :: Type``)           |
+-------------------+---------------+---------------+-------------------------------------------------+
| ``%NC``           | Yes           | No (zero      | Classical mathematics with ``choice``;          |
| (NonComputable)   |               | codegen)      | total, stratified, never runnable               |
+-------------------+---------------+---------------+-------------------------------------------------+
| ``Prop``          | Yes           | No (erased,   | Proof-irrelevant impredicative HOL;             |
| (``-XPropTypes``) |               | ``%0`` bits)  | zero-bit erasure and elimination wall           |
+-------------------+---------------+---------------+-------------------------------------------------+

The allowed mode transitions form a strict preorder with two independent
walls:

.. code-block:: text

                     %P  (partial, executable)
                    ^
                   /  %L <= %P  (zero-cost runtime call)
                  /
                %L  (total, executable)
                  \
                   \  %L <= %NC (embedding into classical math)
                    v
                    %NC (total, non-executable)  <==[choice]==  Prop
                         \                                      ^
                          `-------[Squash / indexing]----------'

* **Execution wall:** No path leads from ``%NC`` to ``%L`` or ``%P``. Neither
  ``%NC <= %L`` nor ``%NC <= %P`` holds.
* **Soundness wall:** No path leads from ``%P`` to ``%L``, ``%NC``, or
  ``Prop``. Neither ``%P <= %L`` nor ``%P <= %NC`` holds.

Why ``%NC`` instead of ``%C``, and ``type data Matchability``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

**Choice of ``%NC`` over ``%C``.** Three concrete reasons rule out ``%C``:

1. **No confusion with classical ``Prop``.** ``Data.Prop.Classical`` already
   provides classical axioms inside ``Prop`` while remaining erased and
   compatible with ``%L`` proof obligations. Labeling the non-executable mode
   ``%C`` ("classical") wrongly implies that ``Prop`` cannot be classical, and
   conflates classical *truth* (erased ``Prop``) with non-computable *data
   extraction* (``choice`` into ``%NC``).
2. **No collision with ``Constraint``.** ``C`` is a standard identifier in
   Haskell signatures for ``Constraint`` variables, categories, and
   continuations.
3. **Explicit operational contract.** Like Lean 4's ``noncomputable`` keyword,
   ``%NC`` states directly at every type signature that the definition is not
   executable.

**Companion ``type data Matchability`` fix (GHC Proposals #106 and #370).**
In ``libraries/ghc-internal/src/GHC/Internal/Types.hs``, ``TerminationMode``
is declared as::

    type data TerminationMode = Logical | Programmatic

Because it uses ``type data`` (GHC Proposal #106), its constructors live
directly in the type namespace without promotion ticks. By contrast,
``Matchability`` on the line directly above it is still a value-level ``data``
declaration::

    data Matchability = Matchable | Unmatchable

Under GHC Proposal #370 (``-XModifiers``), writing a matchability modifier
without importing the short aliases ``M`` and ``U`` from ``GHC.Matchability``
currently requires a promotion tick (``%'Unmatchable``, as in
``GHC.Internal.Size``), and the short alias ``%M`` visually collides with
``%Many`` from ``GHC.Types.Multiplicity``. Changing ``Matchability`` to::

    type data Matchability = Matchable | Unmatchable

eliminates the promotion tick so users can write ``%Matchable`` and
``%Unmatchable`` directly alongside ``%Logical``, ``%Programmatic``, and
``%NonComputable``, with zero ambiguity against ``%Many``.

Proposed Change Specification
-----------------------------

Extending ``TerminationMode`` and source syntax
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

1. **Extension and implications.** ``-XNonComputableTypes`` is an opt-in
   language extension. It implies ``-XModifiers``, ``-XLogicalTypes``,
   ``-XPropTypes``, and ``-XStratifiedTypes``. Importing a module that exports
   ``%NC`` declarations does not require ``-XNonComputableTypes`` unless the
   client writes ``%NC``, ``{-# NONCOMPUTABLE #-}``, or calls a ``%NC``
   definition.
2. **Mode constructors and short names.** Extend ``TerminationMode`` in
   ``GHC.Internal.Types``::

       type data TerminationMode = Logical | Programmatic | NonComputable

   Export the short synonym ``type NC = NonComputable`` alongside ``L`` and
   ``P`` from ``GHC.TerminationMode``. Following
   ``Note [Unqualified termination modifiers]`` in ``GHC.Rename.HsType``,
   ``rnPiModifier`` resolves unqualified ``%NC`` to ``NonComputable`` when
   ``NC`` is not shadowed in local or imported scope.
3. **Arrows, binders, and declaration markers.** Programmers can mark
   non-computable code in three consistent ways:

   * **Function arrows:** ``a %NC -> b`` denotes a total, non-executable
     function whose domain accepts ``%L`` or ``%NC`` arguments (rejecting
     ``%P``) and whose application enters the ``%NC`` judgment.
   * **Dependent binders:** ``foreach (x %NC :: a) -> b`` and
     ``forall (x %NC :: a). b`` bind total non-computable indices usable inside
     ``%NC`` bodies and ``Prop`` specifications.
   * **Top-level declarations:** Following the declaration-mode syntax in
     ``logical-equality.rst`` (``f :: %L ...`` and ``f :: %P ...``), a signed
     top-level value declaration can write ``f :: %NC T`` immediately after
     ``::``, or carry the declaration pragma ``{-# NONCOMPUTABLE f #-}``. This
     marks even nullary constants (such as ``hamelBasis :: %NC ...``) as
     ``NonComputableMode`` bindings.

``choice`` and classical extraction
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``GHC.Internal.NonComputable`` (re-exported by ``Data.Classical.Choice``)
provides one primitive axiom of choice::

    choice :: forall (u :: Level) (a :: U u). Squash a %NC -> a

``choice`` accepts a proof-irrelevant witness ``Squash a :: Prop`` that ``a``
is inhabited and selects an inhabitant of ``a`` inside ``%NC``. There is no
reduction rule ``choice (Squash x) = x``.

Because ``choice`` has a ``%NC`` arrow:

* Invoking ``choice s`` is permitted only inside a ``%NC`` body (a declaration
  marked ``:: %NC`` / ``{-# NONCOMPUTABLE #-}``, or the body of a ``%NC``
  arrow) or inside an erased ``Prop`` index position (via ``%NC -> Prop``).

The chosen type must express the required property. Choice on ``Squash Bool``
promises an element of ``Bool``. To decide ``p``, choose from a subset of
``Bool`` whose ``True`` member carries a proof of ``p`` and whose ``False``
member carries a proof of ``NotP p``. To select a witness satisfying ``p``,
choose from ``Subset a p``, with both the witness and its proof.

The decision and epsilon examples below assume the opt-in ``lem`` from
``Data.Prop.Classical``. Diaconescu's theorem gives excluded middle in a
topos with choice. A corresponding derivation in this calculus remains
open. The indicated constructions require checked introductions of squash
around proof-carrying subsets, including a subset formed from a witness
bound by ``ExistsP``. The typing of that erased introduction and of proof
projection into ``Prop`` from a chosen ``%NC`` subset remain open.

Strict execution and codegen wall
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The compiler enforces the execution wall at three stages so non-computable
terms can never execute at runtime:

1. **Typechecker (``GHC.Tc.Gen.App``, ``GHC.Tc.Gen.Expr``,
   ``GHC.Tc.Gen.Bind``).**
   Every expression checks under an ambient mode judgment
   ``m ∈ {LogicalMode, ProgrammaticMode, NonComputableMode, Prop}``.

   * Referencing a ``NonComputableMode`` binding, applying a ``%NC`` arrow, or
     invoking ``choice`` requires the enclosing judgment to be
     ``NonComputableMode`` or ``Prop`` (index/``Squash`` position).
   * Using a ``NonComputableMode`` expression where ``LogicalMode`` or
     ``ProgrammaticMode`` is required fails immediately with a dedicated type
     error (proposed diagnostic ``TcRnNonComputableInExecutable``).
   * ``main :: IO ()``, FFI ``foreign export`` declarations, ``RULE`` RHSs on
     executable bindings, and Template Haskell compile-time splices always
     check in ``ProgrammaticMode`` (or ``LogicalMode``), so none can call a
     ``%NC`` definition.
   * The design admits ``squashNC`` and erased specifications that mention
     ``%NC`` indices. An executable cast that depends on such evidence
     requires a proof of type-preserving erasure and observation preservation.
     The cast's zero-bit representation alone is insufficient.
2. **Core Lint (``GHC.Core.Lint``).**
   ``lintCoreExpr`` independently verifies that no ``LogicalMode`` or
   ``ProgrammaticMode`` top-level binding, lambda body, or case branch
   references a ``NonComputableMode`` ``Id`` or applies a ``FTF_NonComputable``
   arrow outside erased ``Prop`` / ``Type`` positions.
3. **Zero codegen in ``GHC.CoreToStg`` and ``GHC.Driver.Main``.**

   * During ``CoreToStg``, GHC drops all ``NonComputableMode`` top-level
     bindings after Core Lint and interface generation finish.
   * After the execution wall has been checked through erasure, ``%NC``
     bindings must emit no STG, Cmm, or machine code.
   * If a live executable STG expression ever references a
     ``NonComputableMode`` ``Id``, ``GHC.CoreToStg`` aborts with a compiler
     panic (invariant violation) rather than silently emitting a runtime crash.
   * Linker symbol tables never require an object-file symbol for a ``%NC``
     binding because no executable object file may reference it. (If a
     separate-compilation tool inspects exported metadata, only the ``.hi``
     interface carries the ``%NC`` declaration and its unfolding.)

Strict soundness wall
~~~~~~~~~~~~~~~~~~~~~

``%NC`` is classical, not partial. Every ``%NC`` binding must satisfy the same
logical soundness checks as ``%L``:

1. **No ``%P`` flow into ``%NC``.** ``undefined``, ``error``, partial pattern
   matches, ``IO``, ``unsafeCoerce#``, unguarded general recursion,
   ``{-# TERMINATING #-}``, and ``{-# TRUSTED #-}`` cannot enter ``%NC``
   bindings or ``%NC`` arguments (proposed diagnostic
   ``TcRnProgrammaticInNonComputable``).
2. **Stratification and strict positivity.** Every datatype used in ``%NC``
   must pass ``-XStratifiedTypes`` universe checking (``U u``) and
   ``GHC.Core.Positivity.isStrictlyPositiveDatatype``, preventing Girard's and
   Hurkens' paradoxes inside ``%NC``.
3. **Total recursion.** Recursive ``%NC`` definitions must pass structural
   termination in ``GHC.Tc.Gen.Totality`` or checked ``-XSizedTypes`` decrease.
4. **One-way embedding ``%L -> %NC``.** Every verified ``%L`` binding embeds
   directly into ``%NC`` with no wrapper syntax.

Proposed Library Change Specification
-------------------------------------

Update ``GHC.Internal.Types``::

    -- | Matchability of an arrow in a type or kind (tick-free under -XModifiers).
    type data Matchability = Matchable | Unmatchable

    -- | Evaluation and soundness modes. The indices have no runtime constructors.
    type data TerminationMode = Logical | Programmatic | NonComputable

Update ``GHC.TerminationMode`` in ``base``::

    module GHC.TerminationMode
      ( TerminationMode (..)
      , L
      , P
      , NC
      , reflectEq
      , funext
      , funextAt
      ) where

    type L  = Logical
    type P  = Programmatic
    type NC = NonComputable

The following interface is schematic. The classical operations besides
``choice`` and ``squashNC`` require the proof obligations above. Here
``If True p q = p`` and ``If False p q = q`` select a proposition.
``Subset`` denotes the universe-indexed form of the refinement pair in
``prop-types.rst``. Ordinary ``Either`` expects arguments of kind ``Type``.
The proposed module is ``Data.Classical.Choice``::

    module Data.Classical.Choice
      ( choice
      , squashNC
      , propDecidable
      , decideP
      , epsilon
      , epsilonSpec
      , chooseExists
      , chooseOr
      ) where

    -- | Primitive classical choice: extract a total non-computable element
    -- from a proof-irrelevant non-emptiness witness.
    choice :: forall (u :: Level) (a :: U u). Squash a %NC -> a

    -- | Embed a total non-computable term back into proof-irrelevant Prop.
    squashNC :: forall (u :: Level) (a :: U u). a %NC -> Squash a

    -- | Classical Boolean decision of an arbitrary proposition in %NC
    -- (dependent-binder form of @Prop %NC -> Bool@).
    propDecidable :: forall (p :: Prop) %NC -> Bool

    -- | Proof-carrying classical decision in %NC.
    decideP :: forall (p :: Prop) %NC -> Subset Bool (\b -> If b p (NotP p))

    -- | Hilbert's epsilon operator in %NC.
    epsilon :: forall (u :: Level) (a :: U u).
               Squash a -> (a %U -> Prop) %NC -> a

    -- | Specification of Hilbert's epsilon operator in Prop.
    epsilonSpec :: forall (u :: Level) (a :: U u) (h :: Squash a)
                          (p :: a %U -> Prop).
                   ExistsP a p -> p (epsilon @u @a h p)

    -- | Extract a witness and proof from ExistsP in %NC.
    chooseExists :: forall (u :: Level) (a :: U u) (p :: a %U -> Prop).
                    ExistsP a p %NC -> Subset a p

    -- | Extract a branch from OrP in %NC.
    chooseOr :: forall (p :: Prop) (q :: Prop).
                OrP p q %NC -> Subset Bool (\b -> If b p q)

Examples
--------

Example 1: ``propDecidable`` and Hilbert's ``epsilon`` in ``%NC``

Given the premises above, the intended construction is as follows.

1. Eliminate ``lem @p`` into the squashed decision subset. In each branch,
   introduce the corresponding Boolean together with the proof from that
   branch. ``decideP`` applies ``choice`` to that squash, and
   ``propDecidable`` takes the Boolean from the result.
2. Use ``decideP`` on ``ExistsP a p``. In the inhabited branch, introduce
   ``Squash (Subset a p)`` from the existence proof. Choose from that subset
   and return its witness. The same selection supplies the proof for
   ``epsilonSpec``. In the empty branch, choose from the default
   ``Squash a``. An existence proof rules out this branch.

For the decision regression, ``TrueP`` and ``FalseP`` require opposite
results. The discarded implementation gave ``choice`` either the proof
``Squash True`` or the proof ``Squash False`` at the single type
``Squash Bool``. These inputs are definitionally equal, so the two calls
cannot implement different decisions.

For the epsilon regression, fix the same default at ``a = Bool``. The
predicates ``\b -> EqP b True`` and ``\b -> EqP b False`` both have a
witness. Choosing directly from ``Squash Bool`` after discarding each
predicate again gives definitionally equal inputs. If ``epsilonSpec`` held
for that implementation, it would equate the common result with both
``True`` and ``False``. With predicate-indexed subsets, the two selected
types record the two different obligations.

Example 2: Zorn's Lemma returning a maximal element and Hamel basis
construction. This schema assumes the classical witness operations above
and the separately proved mathematical lemmas, including ``zornExistsP``::

    {-# LANGUAGE DependentTypes, LogicalTypes, NonComputableTypes,
                 PropTypes, StratifiedTypes #-}

    import Data.Classical.Choice
    import Data.Prop
    import GHC.Level

    -- | Any partial order whose chains all have upper bounds is inhabited
    -- (from an upper bound of the empty chain).
    emptyChainInhabited
      :: forall (u :: Level) (a :: U u) (le :: a %U -> a %U -> Prop).
         (forall (c :: a %U -> Prop). Chain le c -> ExistsP a (UpperBound le c))
      -> Squash a
    emptyChainInhabited cb =
      existsElimP (\ @x _ -> squash x) (cb emptyChain emptyChainIsChain)

    -- | Zorn's Lemma: given a partial order where every chain has an upper bound,
    -- returns a maximal element in %NC (not merely an existential in Prop).
    {-# NONCOMPUTABLE zornMax #-}
    zornMax :: forall (u :: Level) (a :: U u) (le :: a %U -> a %U -> Prop).
               PartialOrder a le
            -> (forall (c :: a %U -> Prop). Chain le c -> ExistsP a (UpperBound le c))
            %NC -> a
    zornMax _ cb =
      epsilon (emptyChainInhabited cb) (Maximal le)

    -- | The maximality property lives in Prop, indexing the %NC object zornMax.
    zornMaxIsMaximal
      :: forall (u :: Level) (a :: U u) (le :: a %U -> a %U -> Prop)
                (po :: PartialOrder a le)
                (cb :: forall (c :: a %U -> Prop). Chain le c -> ExistsP a (UpperBound le c)).
         Maximal le (zornMax po cb)
    zornMaxIsMaximal =
      epsilonSpec (emptyChainInhabited cb) (Maximal le) (zornExistsP po cb)

    -- | Hamel basis of an arbitrary vector space V over a field K in %NC.
    -- Applies zornMax to the partial order of linearly independent subsets of V.
    {-# NONCOMPUTABLE hamelBasis #-}
    hamelBasis :: forall (u :: Level) (k :: U u) (v :: U u).
                  Field k -> VectorSpace k v %NC -> (v %U -> Prop)
    hamelBasis fld vs =
      zornMax (linIndepOrder fld vs) (linIndepChainUnion fld vs)

    -- | Proof in Prop that hamelBasis is linearly independent and spans V.
    hamelBasisIsBasis
      :: forall (u :: Level) (k :: U u) (v :: U u)
                (fld :: Field k) (vs :: VectorSpace k v).
         AndP (LinearlyIndependent fld vs (hamelBasis fld vs))
              (Spans fld vs (hamelBasis fld vs))
    hamelBasisIsBasis = ...

Example 3: Execution wall and soundness wall rejections::

    -- REJECTED (TcRnNonComputableInExecutable): main (%P) cannot call %NC.
    -- main :: IO ()
    -- main = print (propDecidable (forall (n :: Nat). EqP n n))

    -- REJECTED (TcRnNonComputableInExecutable): %L function cannot call %NC.
    -- badLogical :: Prop %L -> Bool
    -- badLogical p = propDecidable p

    -- REJECTED (TcRnProgrammaticInNonComputable): %P bottom cannot enter %NC.
    -- badChoice :: %NC Bool
    -- badChoice = choice (squash undefined)

Effect and Interactions
-----------------------

* **Proof-irrelevant propositions (``-XPropTypes``).** ``%NC`` and ``Prop``
  compose through ``choice`` on ``Squash`` and through erased specifications
  of ``%NC`` objects. For example, ``hamelBasisIsBasis`` requires the checked
  introduction and projection rules described above.
* **Universe stratification (``-XStratifiedTypes``).** ``%NC`` uses the exact
  same ``U u`` universe hierarchy as ``%L``. Without stratification,
  ``Type :: Type`` inside ``%NC`` would make ``%NC`` inconsistent even before
  adding ``choice``.
* **Logical modality (``-XLogicalTypes``, ``-XLogical``).** The mode preorder
  embeds ``%L`` into ``%NC``. Executable ``%L`` code must remain independent
  of ``%NC`` after erasure, including when a type mentions an erased index.
* **Sized types (``-XSizedTypes``).** Recursive ``%NC`` constructions (such as
  transfinite or structural inductions in classical math) can use
  ``-XSizedTypes`` to discharge totality obligations.
* **Linear types (``-XLinearTypes``).** Multiplicity annotations remain
  orthogonal to ``TerminationMode``. A ``%NC`` arrow may carry ``%1`` or
  ``%Many`` during typechecking, though ``%NC`` bindings produce no runtime
  code.
* **GHCi and interactive evaluation.** ``:type`` and ``:info`` display ``%NC``
  signatures normally (showing ``%NC`` and ``noncomputable`` metadata).
  Evaluating a ``%NC`` expression at the GHCi prompt fails at typechecking
  time with ``TcRnNonComputableInExecutable`` instead of attempting codegen.
* **Backends and optimization.** Because ``%NC`` bindings never enter STG or
  Cmm, the Simplifier only simplifies ``%NC`` Core to the extent needed for
  unfoldings in ``.hi`` files (for type-level reduction in ``Prop``), and no
  backend needs to implement ``choice``.
* **``type data Matchability`` compatibility.** Changing ``Matchability`` from
  ``data`` to ``type data`` removes unused runtime data constructors
  ``Matchable`` and ``Unmatchable`` (which were never meant to be runtime
  values). Code writing ``%'Matchable`` or ``%'Unmatchable`` continues to work
  or migrates to ``%Matchable`` / ``%Unmatchable``; ``GHC.Matchability``
  continues to export ``M`` and ``U``.

Core, System FC, Interface, and Codegen Design
----------------------------------------------

1. **``TerminationMode`` extension (``GHC.Types.Var``).**
   Extend ``data TerminationMode``::

       data TerminationMode
         = ProgrammaticMode
         | LogicalMode
         | NonComputableMode
         deriving (Eq, Ord, Data, Show)

   Update ``pprTerminationMode`` to print ``%NC`` for ``NonComputableMode``.
   Extend ``FunTyFlag`` with ``FTF_NonComputable`` (preserving existing
   constructors), extend ``ForAllTyFlag`` and ``DepFunTyFlag`` with
   ``NonComputable`` variants, and extend ``IdScope`` (or add a compact
   ``NonComputableInfo`` flag on ``IdInfo``) to mark top-level ``%NC``
   bindings.
2. **Renaming and modifier typechecking (``GHC.Rename.HsType``,
   ``GHC.Tc.Gen.HsType``).**

   * Add ``"NC" -> Just (mkTcOcc "NonComputable")`` to ``rnPiModifier``.
   * Extend ``isTerminationModeTyCon`` and ``tc_pi_modifiers`` in
     ``GHC.Tc.Gen.HsType`` to recognize ``NonComputable`` and require
     ``-XNonComputableTypes``.
   * Support declaration-level ``:: %NC`` and ``{-# NONCOMPUTABLE f #-}`` in
     ``GHC.Parser``, ``GHC.Rename.Bind``, and ``GHC.Tc.Gen.Bind``.
3. **Execution and soundness walls in Core Lint (``GHC.Core.Lint``).**
   Track the ambient ``LintMode`` (``ProgrammaticMode | LogicalMode | NonComputableMode``)
   across top-level bindings, lambdas, and applications in ``GHC.Core.Lint``:

   * Reject any live term occurrence of a ``NonComputableMode`` ``Id`` or
     ``FTF_NonComputable`` application inside ``LogicalMode`` or
     ``ProgrammaticMode`` code.
   * Permit ``NonComputableMode`` terms inside ``Type`` / ``Coercion`` /
     ``Prop`` positions and inside ``NonComputableMode`` bindings.
   * Reject any ``ProgrammaticMode`` variable, bottom, or unverified call
     inside ``NonComputableMode`` bindings.
   * Enforce strict equality of binder ``TerminationMode`` across symmetric
     System FC coercions (``FunCo``, ``ForAllCo``): mode subsumption
     ``%L <= %NC`` is directional and never yields a symmetric coercion.
4. **Zero-codegen lowering (``GHC.CoreToStg``, ``GHC.Driver.Main``).**

   * In ``GHC.Driver.Main``, run ``CoreToStg`` only on executable (``%L`` and
     ``%P``) bindings; filter out all ``NonComputableMode`` top-level bindings
     after interface generation and Core Lint complete.
   * In ``GHC.CoreToStg``, assert that no retained ``StgExpr`` references a
     ``NonComputableMode`` ``Id`` (failing with an explicit internal invariant
     panic if Core Lint was bypassed).
   * Wired-in ``choice`` exists only in Core and interfaces; it has no STG
     primop and no RTS implementation.
5. **Interface serialization (``GHC.Iface.Syntax``, ``GHC.Iface.Type``,
   ``GHC.Settings.Constants``).**

   * Serialize ``NonComputableMode`` in ``IfaceType`` (``FunTyFlag``,
     ``ForAllTyFlag``, ``DepFunTyFlag``, ``IfaceLamBndr``, ``IfaceFunCo``) and
     ``ifIdNonComputable :: !Bool`` on ``IfaceId``.
   * Fold ``ifIdNonComputable`` into the ``IfaceId`` ABI fingerprint in
     ``GHC.Iface.Recomp`` so changing a binding from ``%L`` to ``%NC``
     invalidates executable clients immediately.
   * Coordinate one ``hiVersion`` bump in ``GHC.Settings.Constants``.

The implementation adds the following GHC Note to
``compiler/GHC/Core/Lint.hs``::

    {- Note [NonComputable mode and the execution wall]
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    NonComputableMode (%NC) is a total, non-executable mode in TerminationMode
    alongside LogicalMode (%L) and ProgrammaticMode (%P).

    Two strict walls isolate %NC in both the typechecker and Core Lint:
      1. Execution wall: no LogicalMode or ProgrammaticMode binding may invoke
         a NonComputableMode Id, apply an FTF_NonComputable arrow, or call
         GHC.Internal.NonComputable.choice outside erased Prop/Type positions.
         GHC.Driver.Main strips all NonComputableMode bindings before
         GHC.CoreToStg, emitting zero STG, Cmm, or machine code.
      2. Soundness wall: no ProgrammaticMode variable, bottom, non-positive
         datatype, or unstratified Type::Type term may enter a
         NonComputableMode binding.

    The execution wall must also hold through erasure and nominal coercions.
    A source mode check alone cannot establish constructive canonicity.
    -}

Metatheory and ``dependent-haskell-core`` Mechanization Plan
------------------------------------------------------------

Adjoint-logic and set-theoretic metatheory
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The four-mode system ``{ModeL, ModeP, ModeNC, Prop}`` has these model and
erasure obligations:

1. **Names that a program holds, and names that a type mentions.**
   Adjoint logic relates modes by shifts (Reed 2009; Licata, Shulman, and
   Riley 2017; Pruiksma and Pfenning 2021). Quantitative type theory
   separates the use of a name in a term from its mention in a type
   (McBride 2016; Atkey 2018). The judgment for ``%NC`` has both parts:

   * **Scope and context.** A derivation has a *context* of names that it
     holds, and a *scope* of names that its types may mention. For ``%L``
     and ``%P`` code, each ``%NC`` name is in the scope and not in the
     context: types may mention it, and terms cannot use it. This is the
     execution wall as a condition on two lists of names. In the body of an
     ``%NC`` definition, the same name is in the context.
   * **Binders that extend the scope only.** In executable code,
     ``forall (x %NC :: a). b`` adds ``x`` to the scope and not to the
     context. The mode of ``x`` puts no condition on the sort of ``b``. So a
     ``Prop`` predicate can have an ``%NC`` index without a separate rule
     for application across modes.
   * **Erasure.** Erasure removes such a binder and its argument. So a
     change of the argument must not change the erased term.
     ``DHCore.Dep.NonComputable.BoxErasure`` proves a statement of this kind
     for a small calculus with ``choice``.
   * **Distinct data.** ``choice`` returns data, so conversion must keep
     ``True`` and ``False`` distinct at ``%NC``. A rule
     ``choice (Squash x) = x`` would equate them, because all proofs of
     ``Squash Bool`` are equal. Weakening and contraction on both sides of a
     sequent have the same effect: a cut of two weakened proofs reduces to
     either proof (Girard, Taylor, and Lafont 1989, Appendix B.1). Thus
     ``choice`` must not get a reduction rule, and ``%NC`` must not get
     control operators.

   These are conditions on the rules. They do not prove the two walls. The
   compiler must also check indirect uses through indices, elimination, and
   coercions.
2. **Candidate set-theoretic interpretation of ``ModeNC`` and ``choice``.**
   Following Carneiro's model of Lean (2019), a candidate interpretation
   for the total fragment uses ZFC with inaccessible cardinals
   (Grothendieck universes ``V_{κ_u}``):

   * Each stratified universe ``U u`` interprets as ``V_{κ_u}``.
   * ``Prop`` interprets as the two-element truth-value set ``{∅, {∅}}``.
   * ``Squash a`` interprets as ``{∅}`` when ``⟦a⟧ ≠ ∅`` and as ``∅`` when
     ``⟦a⟧ = ∅``.
   * ``choice :: Squash a %NC -> a`` interprets via ZFC's Axiom of Choice
     selecting a member of any nonempty set ``⟦a⟧``.

   The truth-value interpretation identifies ``Squash Bool`` with
   ``Squash ()``, so equality of those denotations cannot justify
   nominal FC equality with injective projection. Excluded middle has the
   same conflict. The appendix of Cockx and Devriese (2018) proves that
   Martin-Löf type theory with excluded middle and injective type
   constructors is inconsistent. ``%NC`` code must obey the projection rules in
   ``stratified-types.rst`` and ``prop-types.rst``.
   Relative consistency requires an interpretation of all typing,
   conversion, and elimination rules that preserves emptiness of
   ``FalseP`` and ``Void``. The assignments above leave that proof open.
3. **Erasure and constructive canonicity.**
   Erasure must preserve types and executable observations, including
   through ``EqP`` elimination, family reduction, and layout selection.
   Source canonicity for closed ``%L`` terms in the extended calculus
   requires a separate argument. The existing normalization results for
   the constructive fragment do not include these additional rules.

``dependent-haskell-core`` mechanization plan
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The mechanization in ``dependent-haskell-core`` integrates ``%NC`` across the
kernel, surface language, binary artifacts, and GHC Core importer in five
steps:

1. **Four-mode preorder in syntax (``DHCore.Dep.Syntax``,
   ``DHCore.Dep.SystemDE.Syntax``).**
   Extend ``TermMode`` and ``Mode`` with ``ModeNC``. Update ``ModeLe`` to the
   strict preorder ``ModeL <= ModeP`` and ``ModeL <= ModeNC``, and prove the
   negative ordering lemmas ``notModeLePNC``, ``notModeLeNCP``, and
   ``notModeLeNCL``. Add ``EChoice`` (gated on ``ModeNC``) and ``ESquashNC``
   to ``Expr``.
2. **Execution-wall and soundness-wall theorems
   (``DHCore.Dep.NonComputable.ModeWall``).**
   Formalize the typing rules for ``ModeNC``. Keep two lists of names in the
   judgment: the names that a derivation holds, and the names that its types
   may mention. In an executable derivation, a ``ModeNC`` name occurs only in
   the second list. Then prove the phase-separation theorem:
   any closed ``ModeL`` derivation erases all ``ModeNC`` bindings and embeds
   into the pure constructive ``LogicalHasType`` judgment, preserving
   constructive canonicity and ``True /= False`` without re-proving NbE.
3. **Classical soundness specification
   (``DHCore.Dep.NonComputable.ClassicalModel``).**
   Formalize the relative consistency proof architecture for
   ``{ModeL, ModeNC, Prop}`` + ``choice`` parameterized by an abstract
   classical set-universe interface (ZFC + Grothendieck universes), proving
   that ``FalseP`` and ``DVoid`` have no closed ``ModeNC`` inhabitants.
4. **Codegen erasure simulation (``DHCore.Dep.NonComputable.CodegenErasure``).**
   Extend ``DHCore.Dep.Erase`` and ``DHCore.Dep.EraseThm.CallByNeed`` to strip
   all ``ModeNC`` top-level bindings before call-by-need evaluation and prove
   that runtime evaluation of every executable ``ModeL`` and ``ModeP`` entry
   point is bit-for-bit invariant.
5. **Surface ``.dhs``, binary ``.ohs``, and GHC importer
   (``DHCore.Dep.Surface``, ``DHCoreHost.OHS``, ``DHCore.DepImport``).**

   * Extend ``DHCore.Dep.Surface.Parse`` and ``DHCore.Dep.Surface.Elaborate``
     for ``.dhs`` files with ``%NC`` arrows and ``noncomputable`` declarations.
   * Extend ``DHCoreHost.OHS`` to serialize ``ModeNC`` and per-binding
     ``NonComputable`` flags in ``.ohs`` module artifacts and ABI hashes.
   * Extend ``DHCore.DepImport`` to import ``NonComputableMode`` binders,
     ``choice``, and ``%NC`` bindings from GHC Core and reject any executable
     binding that references a ``ModeNC`` symbol.

Implementation Plan
-------------------

Development proceeds in four stages, each verified with ``-dcore-lint``, STG
Lint, Cmm Lint at ``-O0`` and ``-O2``, and the full GHC testsuite:

1. **Stage 1: ``type data Matchability`` fix and ``TerminationMode`` extension.**
   Change ``Matchability`` in ``GHC.Internal.Types`` to ``type data`` (allowing
   tick-free ``%Matchable`` / ``%Unmatchable``), extend ``TerminationMode``
   with ``NonComputable`` and ``GHC.TerminationMode`` with ``NC``, add
   ``-XNonComputableTypes``, and wire ``NonComputableMode`` through
   ``GHC.Types.Var``, ``GHC.Rename.HsType``, ``GHC.Tc.Gen.HsType``, and
   ``GHC.Iface.Type``.
2. **Stage 2: Execution wall, soundness wall, and ``choice``.**
   Add ``GHC.Internal.NonComputable`` and ``Data.Classical.Choice``
   (``choice``, ``squashNC``, ``propDecidable``, ``epsilon``), enforce
   ``TcRnNonComputableInExecutable`` and ``TcRnProgrammaticInNonComputable``
   in the typechecker and ``GHC.Core.Lint``, and support ``:: %NC`` and
   ``{-# NONCOMPUTABLE #-}`` declarations.
3. **Stage 3: Zero-codegen lowering and separate compilation.**
   Strip ``NonComputableMode`` top-level bindings in ``GHC.Driver.Main`` before
   ``GHC.CoreToStg``, add the ``CoreToStg`` assertion panic on leaked ``%NC``
   references, serialize ``ifIdNonComputable`` in ``GHC.Iface.Syntax`` with
   ABI fingerprinting in ``GHC.Iface.Recomp`` under a coordinated ``hiVersion``
   bump, and reject ``%NC`` evaluation directly in GHCi.
4. **Stage 4: End-to-end validation.**
   Verify ``propDecidable``, ``epsilon``, ``zornMax``, and
   ``hamelBasis`` with ``-dcore-lint`` at ``-O0`` and ``-O2`` across separate
   compilation; inspect generated STG/assembly to confirm zero codegen for
   ``%NC`` symbols; verify negative tests rejecting ``%NC -> %L``,
   ``%NC -> %P``, ``main`` calling ``%NC``, and ``%P`` bottoms entering
   ``%NC``.

Costs, Drawbacks, and Backward Compatibility
--------------------------------------------

* **Additional mode flags on binders and arrows.** Adding ``NonComputableMode``
  increases the enumeration size of ``FunTyFlag``, ``ForAllTyFlag``, and
  ``DepFunTyFlag`` (which remain compact nullary pointer-tagged enums with zero
  heap allocation).
* **Separate-compilation rebuild on ``%L``-to-``%NC`` change.** Switching an
  exported function from ``%L`` to ``%NC`` changes its ABI fingerprint and
  breaks executable clients, which is the intended static guarantee.
* **Backward compatibility.** Modules that do not enable
  ``-XNonComputableTypes`` are unaffected. Changing ``Matchability`` to
  ``type data`` removes unused runtime constructors ``Matchable`` and
  ``Unmatchable`` (no published package pattern-matches on ``Matchability`` as
  a runtime value; ``GHC.Matchability`` keeps ``M`` and ``U``).

Alternatives and Unresolved Questions
-------------------------------------

Alternatives
~~~~~~~~~~~~

* **Using ``%C`` instead of ``%NC`` (rejected).**
  As detailed in `Why %NC instead of %C, and type data Matchability`_, ``%C``
  collides visually with ``Constraint`` and obscures the distinction between
  erased classical ``Prop`` and non-executable ``%NC`` data.
* **Emitting runtime ``error "noncomputable"`` stubs instead of rejecting
  ``%NC -> %P`` statically (rejected).**
  Allowing ``main`` to call a ``%NC`` function and crash at runtime violates
  the compile-time executability contract and breaks ahead-of-time guarantees
  for WebAssembly and native targets. Static rejection in the typechecker and
  Core Lint catches accidental calls immediately at compile time.
* **Encoding ``%NC`` as a plain monad ``newtype NC a`` (rejected).**
  A monad cannot prevent ``%P`` bottoms from inhabiting ``NC Void`` without
  the soundness wall, cannot prevent ``unsafePerformIO`` or ``seq`` without
  mode separation, and forces monadic ``do``-notation everywhere instead of
  direct mathematical equations for ``zornMax`` and ``hamelBasis``.

Unresolved questions
~~~~~~~~~~~~~~~~~~~~

1. **Module-wide ``-XNonComputable`` default.** Should GHC later provide a
   module-level ``-XNonComputable`` extension (parallel to ``-XLogical`` and
   Lean 4's ``noncomputable section``) that marks every top-level declaration
   in a pure-mathematics module as ``%NC`` by default?
2. **``%NC`` definitions in typeclass instances.** Should a typeclass instance
   (for example, ``instance DecidableEq a`` constructed classically) be allowed
   to carry ``{-# NONCOMPUTABLE #-}`` so classical instances are available only
   inside ``%NC`` scopes and invisible to executable ``%L`` and ``%P``
   dictionary resolution?
3. **``Unreachable`` linker stubs vs. complete symbol omission.** On platforms
   or debug-info formats where every exported ``IfaceId`` expects an object
   symbol, should ``CoreToStg`` omit ``%NC`` symbols entirely from object files
   (preferred) or emit a non-exported metadata marker?

References
----------

* Jesper Cockx and Dominique Devriese, *Proof-relevant unification: Dependent
  pattern matching with only the axioms of your type theory*, Journal of
  Functional Programming 28:e12, 2018.
* Mario Carneiro, *The Type Theory of Lean*, Master's thesis, Carnegie Mellon
  University, 2019.
* Lean 4, `Init.Classical <https://github.com/leanprover/lean4/blob/master/src/Init/Classical.lean>`_
  (choice from a decision type and a predicate-indexed subtype).
* Radu Diaconescu, *Axiom of Choice and Complementation*, Proceedings of the
  American Mathematical Society 51(1):176–178, 1975.
  `DOI <https://doi.org/10.1090/S0002-9939-1975-0373893-X>`_.
* David Hilbert and Paul Bernays, *Grundlagen der Mathematik*, Vol. II,
  Springer, 1939 (Hilbert's ``epsilon`` operator).
* Jason Reed, *A Judgmental Deconstruction of Modal Logic*, Technical Report,
  Carnegie Mellon University, 2009.
* Daniel R. Licata, Michael Shulman, and Mitchell Riley, *A Fibrational
  Framework for Substructural and Modal Logics*, FSCD 2017, LIPIcs 84:25,
  2017.
* Klaas Pruiksma and Frank Pfenning, *A Message-Passing Interpretation of
  Adjoint Logic*, Journal of Logical and Algebraic Methods in Programming
  120:100637, 2021.
* Conor McBride, *I Got Plenty o' Nuttin'*, in *A List of Successes That Can
  Change the World*, LNCS 9600, pp. 207–233, 2016.
* Robert Atkey, *Syntax and Semantics of Quantitative Type Theory*, LICS 2018,
  pp. 56–65, 2018.
* Jean-Yves Girard, Paul Taylor, and Yves Lafont,
  `Proofs and Types <https://www.paultaylor.eu/stable/Proofs%252BTypes.html>`_,
  Cambridge University Press, 1989, Appendix B.1.
* Yiyun Liu and Stephanie Weirich, *Dependently-Typed Programming with Logical
  Equality Reflection* (System DE), PACMPL 7(ICFP):202, 2023.
* Andreas Abel and Brigitte Pientka, *Well-Founded Recursion with Copatterns
  and Sized Types*, JFP 26:e2, 2016.
* GHC Proposals: `#106 (Type Data) <https://ghc-proposals.readthedocs.io/en/latest/proposals/0106-type-data.html>`_,
  `#242 (Unsaturated Type Families) <https://ghc-proposals.readthedocs.io/en/latest/proposals/0242-unsaturated-type-families.html>`_,
  `#370 (Modifiers) <https://ghc-proposals.readthedocs.io/en/latest/proposals/0370-modifiers.html>`_,
  `#378 (Dependent Type Design) <https://ghc-proposals.readthedocs.io/en/latest/proposals/0378-dependent-type-design.html>`_,
  and local drafts ``specs/logical-equality.rst``, ``specs/sized-types.rst``,
  ``specs/prop-types.rst``, and ``specs/stratified-types.rst``.

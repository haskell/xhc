Sized types and coinductive datatypes for Haskell
=================================================

.. highlight:: haskell
.. header:: Local proposal draft for the experimental dependent Haskell compiler.
.. sectnum::
.. contents::

Introduce ``{-# COINDUCTIVE T #-}`` and ``-XSizedTypes``. Together with
``-XDependentTypes`` and System DE's logical modality (``-XLogicalTypes``,
and the planned ``-XLogical`` and ``-XLogicalData`` module defaults), they
form a compositional foundation for termination, productivity, and logical
reasoning in Haskell. ``{-# COINDUCTIVE T #-}`` marks an algebraic datatype
as a greatest fixed point and enables syntactic guardedness checking for
simple corecursion. ``-XSizedTypes`` adds a well-founded abstract ``Size``
kind, unboxed zero-bit size constraints (``<#`` and ``<=#``), polarized size
variance, call-by-need ``Delayed`` thunks, directional size subtyping, and an
Agda-aligned ``ExtSize`` / ``Infty`` layer that makes ``Infty <# Infty``
ill-kinded by construction. Ordinary Haskell remains partial by default.

Motivation
----------

GHC Proposal #378 (§4.10) leaves ordinary Haskell partial. For proofs,
indexed programs, and logical reflection, GHC provides an opt-in totality
checker in ``GHC.Tc.Gen.Totality`` backed by Size-Change Termination (SCT;
Lee, Jones, and Ben-Amram, POPL 2001) in ``GHC.Tc.Gen.SizeChange`` and a
single-callback syntactic summary in ``GHC.Tc.Gen.CallbackSubterms``.
``GHC.Core.Termination`` independently checks finite logical arguments for
System DE's ``%L`` binders.

Syntactic structural checks and syntactic guardedness reject five common
classes of total and productive programs:

1. **Size-preserving helpers across call boundaries** (``mergeSort``).
   In ``mergeSort``, ``split :: [a] -> ([a], [a])`` returns two sublists that
   are no longer than its input. SCT maps the result of a function call to
   ``ArgOther`` and discards its structural relation to the input, so
   ``mergeSort`` fails termination checking. With ``-XSizedTypes``, ``split``
   records size preservation in its type (``SList i a -> (SList i a, SList i a)``),
   and ``mergeSort`` terminates by transitivity of ``<#``.
2. **Higher-order recursion over nested containers** (``Rose`` trees).
   ``GHC.Tc.Gen.CallbackSubterms`` accepts a direct call ``map roseSize ts``
   only when a single unary callback applies directly to constructor subterms.
   It rejects ``map (roseSize . transform) ts``, ``map roseSize (filter keep ts)``,
   ``traverse``, and ``foldMap`` because the recursive function escapes as a
   first-class value or crosses an intermediate list transformation. With
   ``-XSizedTypes``, ordinary polymorphic ``map``, ``filter``, and ``reverse``
   preserve element types ``Rose j a`` by parametricity without any size
   annotations on the container combinators.
3. **Corecursive streams through non-constructor combinators** (``fibs``).
   Syntactic ``{-# COINDUCTIVE Stream #-}`` guardedness accepts direct
   constructor-guarded definitions such as ``zeros = SCons 0 zeros``, but
   rejects ``fibs = 0 : 1 : zipWith (+) fibs (tail fibs)`` because ``fibs``
   appears under ``zipWith`` and ``tail`` rather than directly under a
   constructor. With ``-XSizedTypes``, ``zipWithS`` preserves size ``i`` and
   ``tailS`` consumes one size step, so ``fibs`` checks compositionally while
   retaining ``O(n)`` call-by-need sharing via ``Delayed``.
4. **Productive higher-order stream combinators and** ``filter``.
   Sized types distinguish size-preserving combinators (``fmap``, ``zipWithS``,
   ``interleave``, and productive step-by-step ``filterStep`` into
   ``StepStream``) from non-productive or size-consuming ones. An unfiltered
   ``filterS :: forall i a. (a -> Bool) -> Stream i a -> Stream i a`` and
   ``evens :: forall i a. Stream i a -> Stream i a`` are rightly rejected as
   size-preserving (accepting ``evens`` at ``i -> i`` would accept the
   diverging stream ``bad = SCons 0 (delay (\ @j -> evens @j (bad @j)))``),
   whereas ``evens`` on completed streams is accepted and cannot be called
   inside an unguarded self-recursive stream.
5. **Composed coinductive proofs** (``bisimRefl`` and ``bisimTrans``).
   Under syntactic guardedness alone, ``bisimRefl`` checks, but chaining a
   helper lemma with a coinductive hypothesis through ``bisimTrans`` fails
   because ``bisimTrans`` is not a constructor. With ``-XSizedTypes``,
   ``bisimSym`` and ``bisimTrans`` preserve size ``i``, enabling modular
   coinductive proofs ("coinduction up-to") verified directly by the type
   checker.

Proposed Change Specification
-----------------------------

The design targets full Agda-level sized-type expressiveness—including
implicit size subtyping, bounded quantifier sugar ``forall (j <# i).``, and
predicative infinite sizes ``Infty``—while closing every known Agda soundness
loophole (issues #1201, #1946, #2820, and #3026). Delivery proceeds on a
dedicated ``sized-types`` branch in four incremental phases starting with
``{-# COINDUCTIVE T #-}``.

Coinductive datatypes (Phase 0)
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Introduce the declaration pragma ``{-# COINDUCTIVE T #-}`` for top-level
algebraic datatypes ``T`` (gated on ``-XDependentTypes`` or ``-XSizedTypes``;
rejected on ``newtype``, ``type``, class, and ``data family`` declarations).

1. **Fixpoint flavour.** ``AlgTyCon`` records ``DataFixpoint``
   (``InductiveData | CoinductiveData``). Ordinary ``data`` declarations keep
   ``InductiveData``. ``{-# COINDUCTIVE T #-}`` sets ``CoinductiveData``.
2. **Strict positivity.** Every ``CoinductiveData`` declaration must satisfy
   the strict positivity check in ``GHC.Tc.Gen.Totality`` (including type
   families and indices; ``Note [Positivity through type families and indices]``).
3. **Mandatory laziness on recursive fields.** Every field of a constructor
   of a ``CoinductiveData`` type whose type mentions ``T`` (or a peer in the
   recursive SCC of ``T``) must be lazy. An explicit ``!`` bang is a
   compile-time error. Under ``-XStrictData``, GHC rejects recursive fields of
   a ``CoinductiveData`` type unless the user writes an explicit ``~`` (or
   wraps the field in ``Delayed`` under ``-XSizedTypes``).
4. **Suppression of inductive subterms.** ``GHC.Tc.Gen.SizeChange`` must never
   emit structural subterm edges (``SizePat`` or ``ArgApp``) for fields of a
   ``CoinductiveData`` type. Pattern matching a stream does not decrease a
   well-founded inductive order.
5. **Syntactic guardedness.** For an unsized ``CoinductiveData`` return type,
   ``GHC.Tc.Gen.Totality`` checks direct constructor guardedness: every
   recursive call in the SCC must sit directly inside a lazy recursive field
   of a constructor of the SCC, with no intervening function calls,
   destructors, or strict positions. Verified bindings receive
   ``VerdictProductive CoreTotalityProv``, which satisfies ``{-# TOTAL f #-}``.

Phase 0 adds the following GHC Note directly to
``compiler/GHC/Tc/Gen/Totality.hs`` to anchor the extension point for
``-XSizedTypes``::

    {- Note [Coinductive datatypes and future SizedTypes]
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    A datatype carrying {-# COINDUCTIVE T #-} is recorded with
    @algTcFixpoint = CoinductiveData@ on its 'AlgTyCon' and serialized in
    'IfaceData'. Unlike inductive datatypes (@InductiveData@), values of @T@
    represent potentially infinite greatest fixed points (nu) rather than
    finite least fixed points (mu).

    Three invariants are shared between Phase 0 syntactic guardedness and
    the full -XSizedTypes extension:

      1. Strict positivity applies equally to inductive and coinductive
         datatypes (see Note [Positivity through type families and indices]).
      2. Recursive fields of a @CoinductiveData@ type must be lazy: strict
         fields (@!@) force corecursion at construction time and destroy
         productivity.
      3. 'GHC.Tc.Gen.SizeChange' must NEVER emit inductive structural subterm
         edges ('SizePat', 'ArgApp', or 'ArgElemOf') through fields of a
         @CoinductiveData@ type. Mixing inductive elimination with coinductive
         introduction causes Agda issue #1946.

    Extension point for -XSizedTypes:
      * Phase 0 certifies unsized @CoinductiveData@ bindings via direct
        syntactic constructor guardedness and emits 'VerdictProductive'.
      * When -XSizedTypes is implemented on the @sized-types@ branch,
        'AlgTyCon' and 'IfaceData' extend this metadata with
        @algTcSizeVariances :: [SizeVariance]@ (covariant '+' for inductive
        size parameters, contravariant '-' for coinductive size parameters).
      * Sized recursive and corecursive SCCs bypass syntactic guardedness and
        feed proven primitive size edges (@<#@ -> 'SctStrict', @<=#@ ->
        'SctEq') into 'GHC.Tc.Gen.SizeChange.sizeChange' in a domain disjoint
        from inductive value parameters.
    -}

Source syntax and scope
~~~~~~~~~~~~~~~~~~~~~~~

1. ``-XSizedTypes`` is an opt-in language extension. It does not imply
   ``-XDependentTypes`` or ``-XLogicalTypes``, though it composes with
   both. Importing a module that exports sized datatypes or functions does not
   require the client to enable ``-XSizedTypes`` unless the client writes
   bounded quantifier sugar or defines new sized datatypes.
2. **Operators and identifiers.** ``Data.Type.Ord`` and ``GHC.TypeNats``
   already export ``type (<)`` and ``type (<=)`` over the ``Compare`` type
   family. Overloading ``Compare`` for ``Size`` would expose size comparisons
   to type families and violate size parametricity. ``-XSizedTypes`` therefore
   uses dedicated unboxed constraint operators ``(<#)`` and ``(<=#)`` (kind
   ``Size -> Size -> CONSTRAINT ZeroBitRep``) and optional boxed unary classes
   ``SizeLt`` and ``SizeLe`` (kind ``Size -> Size -> Constraint``).
3. **ASCII constructors.** In standard Haskell lexing, Unicode ``↑``
   (``U+2191``) and ``∞`` (``U+221E``) are math symbols (``Sm``), which parse
   as infix operators rather than prefix operators or nullary type
   constructors. ``-XSizedTypes`` uses ASCII identifiers ``Size0``,
   ``SizeUp``, ``SizeMax``, and (in Phase 3) ``Fin`` and ``Infty``.
4. **Bounded quantifier sugar (Phase 2).** In Phase 1, users write standard
   GHC qualified types::

       forall (j :: Size). (j <# i) => T
       forall (j :: Size). (j <=# i) => T

   Phase 2 adds surface syntax sugar in the parser and renamer::

       forall (j <# i). T     -- desugars to: forall (j :: Size). (j <# i) => T
       forall (j <=# i). T    -- desugars to: forall (j :: Size). (j <=# i) => T

   The sugar also applies in visible binders (``forall (j <# i) -> T``) and
   lambda type-pattern abstractions. It introduces no new Core construct.
5. **Parameter ordering convention.** Placing ``(i :: Size)`` before payload
   type parameters (``SList i a``, ``Stream i a``, ``Rose i a``) aligns with
   Haskell's ``Functor``, ``Foldable``, and ``Traversable`` classes:
   ``instance Functor (SList i)`` and ``instance Functor (Stream i)`` are
   size-preserving by construction.

Size algebra and entailment
~~~~~~~~~~~~~~~~~~~~~~~~~~~

In Phases 1–2, every expression of kind ``Size`` denotes a strictly bounded
ordinal ``alpha < Omega`` below a fixed regular limit ordinal ``Omega``.
``Size0`` denotes ``0``, ``SizeUp i`` denotes ``alpha + 1`` (injective), and
``SizeMax i j`` denotes ``max(alpha, beta)`` (unmatchable join).

The constraint solver in ``GHC.Tc.Solver`` implements the following sound
entailment rules for ``(<#)`` and ``(<=#)``::

    (S-Refl)     ------------------------      (S-Zero)     ------------------------
                 G |- i <=# i                               G |- Size0 <=# i

    (S-UpLt)     ------------------------      (S-LtToLe)   G |- i <# j
                 G |- i <# SizeUp i                         ------------------------
                                                            G |- i <=# j

    (S-TransLe)  G |- i <=# j   G |- j <=# k   (S-TransLt)  G |- i <# j   G |- j <# k
                 ---------------------------                -------------------------
                 G |- i <=# k                               G |- i <# k

    (S-LtLe)     G |- i <# j    G |- j <=# k   (S-LeLt)     G |- i <=# j  G |- j <# k
                 ---------------------------                -------------------------
                 G |- i <# k                                G |- i <# k

    (S-UpMono)   G |- i <=# j                  (S-UpStrict) G |- i <# j
                 ---------------------------                -------------------------
                 G |- SizeUp i <=# SizeUp j                 G |- SizeUp i <# SizeUp j

    (S-LtUp)     G |- i <# SizeUp j            (S-UpLe)     G |- SizeUp i <=# j
                 ---------------------------                -------------------------
                 G |- i <=# j                               G |- i <# j

    (S-MaxL)     ---------------------------   (S-MaxR)     ---------------------------
                 G |- i <=# SizeMax i j                     G |- j <=# SizeMax i j

    (S-MaxLubLe) G |- i <=# k   G |- j <=# k   (S-MaxLubLt) G |- i <# k   G |- j <# k
                 ---------------------------                -------------------------
                 G |- SizeMax i j <=# k                     G |- SizeMax i j <# k

For all ordinals ``alpha`` and ``beta`` (finite or transfinite),
``alpha < beta <=> alpha + 1 <= beta`` and ``alpha < beta + 1 <=> alpha <= beta``.
No rule invents a predecessor for an arbitrary size variable ``i``, because
``i`` may denote ``Size0`` or a limit ordinal.

**Decision procedure.** Every atomic size term normalizes to ``v + c`` where
``v`` is a ``Size`` ``TyVar`` or ``Size0`` and ``c >= 0`` counts nested
``SizeUp`` constructors. Every atomic constraint normalizes via ``(S-UpLe)``
to a difference constraint ``u + c1 <= v + c2`` (encoding ``u <# v`` as
``u + 1 <= v``). ``SizeMax`` on the left splits conjunctively; ``SizeMax`` on
the right succeeds if any branch entails the goal. Given constraints in the
local scope form a small weighted directed graph (typically 2–10 nodes).
Shortest-path closure runs in ``O(|V| * |E|)`` time, synthesizes explicit
zero-bit Core evidence terms, and reports negative cycles (``i <# i``, such as
``j <# Size0``) to GHC's pattern-match coverage checker (PMC) as inaccessible
branches.

**Phase 1 vs. Phase 2 solver architecture.** Phase 1 solves constraints over
rigid, explicit sizes using Bellman-Ford shortest paths, which directly yield
exact bounds and minimal Core ``size*#`` evidence terms. When Phase 2 adds
flexible size meta-variables during implicit ``SizeSub#`` elaboration, the
solver can keep Bellman-Ford as the rigid fast path and fall back to Agda's
``Agda.TypeChecking.SizedTypes.WarshallSolver`` all-pairs dioid closure when
flexible size meta-variables are present.

Datatypes, polarity, and strict-field rules
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Every datatype ``T`` with one or more ``Size`` parameters must satisfy five
well-formedness checks:

1. **Uniform size parameters.** Each size parameter ``i :: Size`` must appear
   uniformly in the result type of every constructor of ``T`` (always
   ``T ... i ...``, never ``T ... Size0 ...`` or ``T ... (SizeUp j) ...``).
   Constructors express size decreases using existential ``(j <# i) =>``
   constraints (inductive) or ``Delayed i`` / lazy ``forall j. (j <# i) =>``
   fields (coinductive).
2. **Parametric non-inspection of** ``Size``. Closed and open type families
   must not pattern-match on ``Size`` expressions. ``Size`` has no term
   constructors, no ``Typeable`` discrimination, and no ``KnownSize`` runtime
   reflection.
3. **Strict positivity.** Both inductive and coinductive sized datatypes must
   be strictly positive in all recursive occurrences.
4. **Polarized size variance (Abel, MSCS 2008).** Polarities
   ``{+, -, inv, irr}`` (covariant, contravariant, invariant, irrelevant)
   propagate through constructor fields, flipping across function domains
   ``A -> B`` and composing with imported ``TyCon`` size variances:

   * In an existential constraint ``(j <# i)`` or ``(j <=# i)`` of an
     inductive constructor, ``i`` has polarity ``+``.
   * In a universal field ``forall j. (j <# i) => B`` or ``Delayed i f``,
     ``i`` has polarity ``-``.
   * **Inductive** ``T``: every size parameter ``i`` must have polarity ``+``
     (or ``irr``) in every constructor payload, and every recursive occurrence
     of the SCC of ``T`` in a constructor field must use a size ``j`` with
     ``j <# i`` entailed by the constructor's context. Non-recursive base
     constructors (such as ``SNil :: forall i a. SList i a``) may omit
     ``(j <# i)`` ("base-at-0" semantics, preserving Haskell laziness in
     functions such as ``take Zero _ = SNil``).
   * **Coinductive** ``T`` (``{-# COINDUCTIVE T #-}``): every size parameter
     ``i`` must have polarity ``-`` (or ``irr``) in every constructor payload,
     and every recursive occurrence of the SCC of ``T`` must occur under
     ``Delayed i`` (or a lazy ``forall j. (j <# i) => ...`` field) at ``j <# i``.
5. **Mandatory Nominal role.** Role inference in ``GHC.Tc.TyCl.Utils``
   forces role ``Nominal`` on every ``Size`` (and ``ExtSize``) parameter of
   every datatype, newtype, and ``Delayed``. Payload type parameters retain
   their normal inferred roles (for example, ``SList i Int`` remains
   ``Coercible`` to ``SList i (Sum Int)``).

Size subtyping and implicit elaboration
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Size subtyping is represented by the unboxed zero-bit predicate
``SizeSub# :: forall {r :: RuntimeRep}. TYPE r -> TYPE r -> CONSTRAINT ZeroBitRep``
and the directional cast ``coerceSize :: SizeSub# a b => a -> b``. Entailment
follows polarized structural congruence with **no symmetry rule**::

    (Sub-Refl)   -------------------------
                 G |- SizeSub# a a

    (Sub-Trans)  G |- SizeSub# a b    G |- SizeSub# b c
                 --------------------------------------
                 G |- SizeSub# a c

    (Sub-Ind)    T inductive, variance(T, k) = +    G |- i <=# j
                 ---------------------------------------------------
                 G |- SizeSub# (T ... i ...) (T ... j ...)

    (Sub-Coind)  C coinductive, variance(C, k) = -  G |- j <=# i
                 ---------------------------------------------------
                 G |- SizeSub# (C ... i ...) (C ... j ...)

    (Sub-Fun)    G |- SizeSub# a2 a1    G |- SizeSub# b1 b2
                 -------------------------------------------
                 G |- SizeSub# (a1 -> b1) (a2 -> b2)

    (Sub-Delay)  G |- j <=# i    forall k. G, k <# j |- SizeSub# (f k) (g k)
                 -----------------------------------------------------------
                 G |- SizeSub# (Delayed i f) (Delayed j g)

* **Phase 1 (MVP):** Programmers insert explicit ``coerceSize`` calls when
  widening an inductive value or narrowing a coinductive value (for example,
  in ``diffs`` or ``Delay`` ``bind``). Type inference remains purely
  unification-based.
* **Phase 2a (Rigid-size implicit subtyping):** Extend GHC's bidirectional
  subsumption checker (``GHC.Tc.Utils.Unify.tcSubType``) via
  ``tcTryRigidSizeSub`` so that when an inferred type ``actual`` and checked
  type ``expected`` share the same outer structure, contain no unsolved
  flexible ``Size`` / ``ExtSize`` meta-variables, and differ only in rigid
  size arguments at polarized positions, the typechecker emits a Wanted
  ``SizeSub# actual expected`` constraint and elaborates a ``WpSizeCoerce``
  wrapper (desugaring to zero-cost ``coerceSize#``) automatically. Explicit
  ``coerceSize`` remains available for ambiguous higher-rank or polymorphic
  sites, while flexible size meta-variable solving (Phase 2b, using Agda's
  ``WarshallSolver``) is deferred.

Two-kind extension with ``ExtSize`` and ``Infty`` (Phase 3)
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

In Phases 1–2, unbounded coinductive types use ``CoInf (\i -> Stream i a)``
and unbounded inductive types use ``exists (i :: Size). SList i a``. This
keeps the MVP single-kinded and avoids impredicativity in ``Maybe`` or ``[]``.

To match Agda's ergonomics where ``Stream Infty a`` and ``SList Infty a`` are
first-class predicative types without ``CoInf`` wrapping—while keeping
``Infty <# Infty`` **impossible by construction**—Phase 3 introduces a second
kind ``ExtSize`` (ordinals ``<= Omega``)::

    data ExtSize                         -- PrimTyCon :: Type (type-level only)
    type Fin   :: Size -> ExtSize        -- Embedding of bounded ordinals (< Omega)
    type Infty :: ExtSize                -- Limit top ordinal Omega

    -- Kind-generalized ordering and Delayed (k restricted to Size or ExtSize):
    type (<#)    :: forall {k :: Type}. Size -> k -> CONSTRAINT ZeroBitRep
    type (<=#)   :: forall {k :: Type}. k    -> k -> CONSTRAINT ZeroBitRep
    type Delayed :: forall {k :: Type}. k -> (Size %U -> Type) -> Type

    -- Additional entailment axioms:
    (S-FinInf)   --------------------------     (S-LeInf)   ---------------------
                 G |- i <# Infty                            G |- s <=# Infty

    (S-FinMono)  G |- i <=# j                   (S-FinLt)   G |- i <# Fin j
                 --------------------------                 ---------------------
                 G |- Fin i <=# Fin j                       G |- i <# j

Because the left-hand side of ``(<#)`` has kind ``Size`` (never ``ExtSize``)
and ``SizeUp :: Size -> Size`` accepts only bounded ``Size``, **both
``Infty <# Infty`` and ``SizeUp Infty`` are kind errors**. GHC's type
validity checker (``GHC-92856``) and Core Lint additionally reject instantiating
``{k}`` on ``(<#)``, ``(<=#)``, or ``Delayed`` to any kind other than ``Size``
or ``ExtSize``. Both ``Size`` and ``ExtSize`` enforce mandatory ``Nominal``
roles and parametric non-inspection.

Datatypes parameterized by ``(s :: ExtSize)`` gain two sound limit rules:

1. **Inductive limit unfolding** (``mu^Infty F = union_{j < Infty} mu^j F``):
   Pattern matching a recursive constructor on ``xs :: SList Infty a`` unpacks
   a fresh bounded ``j :: Size`` with ``j <# Infty`` and ``xs' :: SList (Fin j) a``.
   Any recursive function over ``SList s a`` can therefore consume
   ``SList Infty a`` directly, and Phase 2a implicit subtyping automatically
   widens ``SList (Fin i) a`` to ``SList Infty a`` via ``Fin i <=# Infty``.
2. **Coinductive limit introduction** (``nu^Infty F = inter_{j < Infty} nu^j F``):
   A wired-in zero-cost combinator::

       closeCo :: forall (c :: ExtSize %U -> Type).
                  (forall (i :: Size). c (Fin i)) -> c Infty

   Both the typechecker (``GHC.Tc.Module.checkCloseCoUses``, ``GHC-92855``)
   and Core Lint (``lintCloseCoApp``) verify that ``c`` reduces to a concrete,
   strictly positive, contravariant ``CoinductiveData`` application (upper
   semi-continuous by definition), and ``CoreToStg`` erases ``closeCo#`` to the
   identity while preserving top-level CAF ``O(n)`` sharing. Phase 2a implicit
   subtyping automatically narrows ``Stream Infty a`` to ``Stream (Fin i) a``.
   For example::

       tailInf :: Stream Infty a -> Stream Infty a
       tailInf s = closeCo @(\t -> Stream t a) (\ @i -> force @Infty @i (stail s))

Phase 3 may additionally allow invisible ``Fin`` coercion in surface type
applications when a ``Size`` variable is supplied at an ``ExtSize`` slot,
giving Agda-like source syntax (``SList i a`` alongside ``SList Infty a``)
without weakening the two-kind Core invariant.

Sized recursion and Size-Change Termination
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``-XSizedTypes`` certifies ordinary top-level and local recursive SCCs
directly in ``GHC.Tc.Gen.Totality`` and ``GHC.Tc.Gen.SizeChange`` without
forcing users into a single ``fix`` combinator:

1. Each node in an SCC collects both its inductive value parameters and its
   ``Size``-kinded ``TyVar`` binders.
2. For each call ``f -> g`` inside the SCC, the size solver tests the active
   Given size constraints at the call site:
   * ``arg_b <# param_a`` emits an ``SctStrict`` edge ``(a, b)``.
   * ``arg_b <=# param_a`` emits an ``SctEq`` edge ``(a, b)``.
3. ``Size`` positions and inductive value positions stay in **disjoint
   domains**: no edge connects a ``Size`` position to a value position, and no
   structural subterm edge is emitted for any ``CoinductiveData`` field.
4. ``GHC.Tc.Gen.SizeChange.sizeChange`` verifies the combined call graph.

Because both ``Size`` (ordered by ``<#``) and strictly positive inductive
values (ordered by structural subterms) are independently well-founded, their
disjoint union preserves Theorem 4 of Lee, Jones, and Ben-Amram (POPL 2001).
This handles single-size recursion (``mergeSort``, ``roseMap``, ``fibs``,
``bisimTrans``), lexicographic multi-size recursion (Ackermann on ``SNat i ->
SNat j -> Nat``), mutually recursive sized SCCs, and mixed structural-plus-sized
recursion in one pass.

Soundness and Agda's #1946 inconsistency
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Agda's ``--sized-types`` flag is incompatible with ``--safe`` due to four
interacting bugs:

* **Agda #1201 and #3026** (``∞ < ∞``): Agda combined ``forall i. i < ↑i``
  with ``↑∞ = ∞``, deriving ``∞ < ∞``. That broke well-foundedness of ``<``
  and allowed well-founded induction on ``Size`` to loop at ``∞`` and prove
  ``⊥``.
* **Agda #1946 (inductive-coinductive collapse):** Andreas Abel showed that
  an inductive datatype ``data U (i : Size) = c ((s : SizeLt i) -> U (getSize s))``
  can be inhabited by sized recursion ``inh i = c (\ (size j) -> inh j)`` and
  eliminated into ``⊥`` by structural higher-order subterm recursion
  ``empty (c f) = empty (f (size ∞))``, exploiting both contravariant ``i`` on
  an inductive type and ``∞ < ∞``.
* **Agda #2820 (equality vs. size irrelevance):** Equating distinct sizes by
  irrelevance while transporting ``j < i`` along propositional equality
  ``i ≡ j`` derives ``i < i``.
* **GHC Coercible hazard:** If a ``Size`` parameter receives role
  ``Phantom``, ``Data.Coerce.coerce`` coerces ``SList i a`` to ``SList j a``
  for ``j <# i``, immediately inhabiting ``Void`` via ``loop xs = loop @j (coerce xs)``.

``-XSizedTypes`` blocks all four hazards with six independent walls:

1. **No** ``Infty <# Infty``: ``Size`` holds only bounded ordinals
   (Phases 1–2), and in Phase 3 ``(<#) :: Size -> ExtSize -> CONSTRAINT ZeroBitRep``
   makes ``Infty <# Infty`` and ``SizeUp Infty`` ill-kinded.
2. **Well-founded recursion eliminates semi-continuity checks:**
   Earlier successor-based systems (``fix :: (forall i. P i -> P (SizeUp i)) -> P Infty``;
   Abel, LMCS 2008) required upper semi-continuity to jump from finite sizes
   to ``Infty``. Following Abel (FICS 2012) and Abel and Pientka (ICFP 2013;
   JFP 2016), checking recursive functions uniformly for arbitrary bounded ``i``
   with strict ``j <# i`` descent covers ``Size0``, successors, and limits
   simultaneously without a limit-jump rule. (Phase 3's ``closeCo`` applies
   only to contravariant coinductive types, which are upper semi-continuous by
   construction.)
3. **Polarized size variance:** Inductive types must be covariant (``+``) and
   coinductive types contravariant (``-``) in ``Size``, rejecting Agda #1946's
   ``U`` as an inductive type.
4. **No inductive subterms on codata:** Even if ``U`` is marked
   ``{-# COINDUCTIVE U #-}``, ``GHC.Tc.Gen.SizeChange`` refuses structural
   subterm descent through the fields of ``U``.
5. **Mandatory Nominal role and strict nominal size equality:** Every
   ``Size``/``ExtSize`` parameter has role ``Nominal``, and ``ProofIrrelProv``
   / ``E-AppCongIrrel`` never equates distinct size variables.
6. **Parametric non-inspection and lazy codata:** ``Size`` cannot be
   scrutinized by type families, GADTs, or ``Typeable``, and recursive fields
   of ``CoinductiveData`` types must be lazy.

Synergy with System DE (``-XLogical`` / ``-XLogicalData``)
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

This section describes the proposed integration of ``-XDependentTypes``,
``-XLogicalTypes``, the logical module defaults, and ``-XSizedTypes``.

**1. How SizedTypes empowers System DE (GHC.Core.Termination and reflectEq).**
The current checker admits selected finite arguments and saturated calls
to certified functions over closed structural types. This includes some
recursive functions with unconditional built-in totality evidence and
checked bodies. See the `recursive logical result test <../../../testsuite/tests/dependent/should_run/SystemDETotalLogicalReturn.sh>`_.
``GHC.Driver.NativeNatTransport`` separately checks a restricted structural
induction fragment for erased ``reflectEq`` proofs.

The proposed integration uses sized types to extend this certification:

* A recursive or higher-order function carrying ``%L`` binders and verified by
  ``-XSizedTypes`` (such as ``split``, ``mergeSort``, ``roseMap``, or
  ``roseSize``) publishes ``VerdictTotal CoreTotalityProv`` in its interface
  alongside its ``%L`` type signature. ``GHC.Core.Termination`` can admit
  saturated calls to such functions as logical results across separate
  compilation without inspecting their Core unfoldings at every client site,
  provided every argument satisfies the logical judgment and all type
  parameters respect strict positivity.
* Erased ``reflectEq`` proofs and erased ``forall (x %L :: T).`` arguments can
  reduce and reason over size-verified functions (for example, proving
  ``length (mergeSort xs) :~: length xs`` or ``roseSize (roseMap f t) :~: roseSize t``)
  without ad-hoc structural-induction encodings.
* The target admits productive coinductive definitions (``fibs``, ``zipWithS``)
  and coinductive bisimulations (``Bisim``, ``bisimTrans``) as logical codata
  with separate checked productivity evidence.
  ``reflectEq`` may unfold finite observation prefixes of logical streams
  (such as ``headInf fibs :~: 0`` and ``headInf (tailInf fibs) :~: 1``), while
  System DE's inductive eliminator (``T-Ind``) remains strictly forbidden on
  ``CoinductiveData`` scrutinees.

**2. How System DE protects SizedTypes from Haskell bottoms and seq.**
In ordinary programmatic Haskell (``%P``), lazy evaluation admits
``undefined``, ``error``, partial matches, ``unsafeCoerce#``, FFI,
non-positive datatypes, and arbitrary ``seq``. Without mode separation, a
programmatic ``undefined :: SList i a`` or partial ``%P`` helper can still
break termination at runtime.

The proposed integration must preserve the ``%L`` / ``%P`` boundary.

* Mode separation guarantees that programmatic (``%P``) terms, ``undefined``,
  non-positive ``%P`` datatypes, and ``unsafeCoerce#`` cannot flow into ``%L``
  arguments or ``%L`` function bodies.
* In the other direction, programmatic callers invoke ``%L`` and sized
  functions directly at zero runtime cost: ``%L`` is a sub-mode of ``%P``
  (``%L ⊆ %P``), and under Phase 2–3 subtyping every bounded size satisfies
  ``i <: Infty``. Library authors therefore write one logical, size-verified
  definition and reuse it from both ``%L`` proofs and ``%P`` application code.
* The proposed `logical module defaults <logical-equality.rst#logical-modules-future-stage>`_
  check logical datatypes and, under ``-XLogical``, declaration bodies.
  Sized types can supply evidence for decrease or productivity. A ``%P``
  binder changes the input contract of that binder. The proposal treats
  the programmatic boundary for declarations separately.
* The combined language must preserve type safety and demand behavior in
  ``%P``, including for ``coerce``, ``Delayed``, and ``j <# Size0`` branches.
  The logical fragment requires proofs of termination for inductive
  computations, productivity for admitted codata, and uninhabitedness
  of ``Void``.

**3. Universe stratification (System DE Soundness Obligation #3) and Size.**
As recorded in ``logical-equality.rst`` ("Logical soundness obligations"),
logical consistency of ``%L`` requires universe stratification because
``Type :: Type`` admits Hurkens' paradox independently of recursion. When
universe stratification lands for ``%L``:

* ``Size`` and ``ExtSize`` inhabit a dedicated, small, non-cumulative index
  sort (``SizeUniv``, outside ``Type ℓ``, following Agda and Abel, Vezzosi,
  and Winterhalter, ICFP 2017).
* Quantifying ``forall (i :: Size). T i`` does not raise the universe level of
  ``T``: ``CoInf (\i -> Stream i a)`` stays at the same level as ``a`` without
  introducing impredicativity.
* No type in ``Type ℓ`` can be injected into ``Size``, and no ``Type ℓ``
  elimination can inspect ``Size``.
* Before universe stratification lands, GHC represents ``Size`` and ``ExtSize``
  as abstract ``PrimTyCon`` constructors of kind ``Type`` (matching GHC Core
  Lint's single-sort invariant) while forbidding ``Size`` / ``ExtSize`` in
  runtime ``Id`` and ``foreach`` binders.

**4. Interaction with TRUSTED pragmas and POSITIVE open type families.**
Real libraries occasionally cross boundaries that neither syntactic SCT nor
sized types can prove directly (such as FFI primitives, arithmetic measures,
or open type-family abstractions):

* **Audited trust boundaries** (``{-# TRUSTED f #-}`` / ``{-# TERMINATING f #-}``):
  Just as ``-Wterminating-pragmas`` audits transitive reliance on
  ``{-# TERMINATING f #-}``, a broader trust-boundary pragma
  ``{-# TRUSTED f #-}`` (audited by ``-Wtrusted-pragmas``) lets authors mark
  explicitly assumed bindings. Crucially, assumed bindings carry explicit
  trust provenance in ``.hi`` (never ``CoreTotalityProv``), fail
  ``{-# TOTAL f #-}`` and ``-Werror=trusted-pragmas``, and **never** silently
  enter ``%L`` or authorize ``reflectEq`` without an explicit trust boundary.
* **Checked positivity and variance for open families** (``{-# POSITIVE F #-}``):
  ``Note [Positivity through type families and indices]`` in ``Totality.hs``
  conservatively treats every open type family ``F`` as a potential negative
  occurrence of every ``TyCon`` because downstream modules may add arbitrary
  instances. A checked contract pragma ``{-# POSITIVE F #-}`` (extended under
  ``-XSizedTypes`` to record parameter polarities on ``IfaceFamily``)
  instructs GHC to verify **every** ``type instance F ...`` at instance
  declaration time for strict positivity (and size variance ``+`` / ``-``)
  across all modules. Unlike ``{-# TRUSTED #-}``, ``{-# POSITIVE F #-}`` is a
  machine-checked invariant rather than an unchecked axiom, allowing
  extensible sized and coinductive container libraries to remain sound under
  separate compilation and ``%L``.

Core representation, erasure, and optimization invariants
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``-XSizedTypes`` introduces **zero new constructors** in ``GHC.Core.Expr``,
``GHC.Core.TyCo.Rep.Type``, or ``GHC.Core.Coercion``:

1. **Zero-cost erasure of sizes and constraints.**
   ``forall (i :: Size).`` compiles to an ordinary ``ForAllTy`` over a
   ``TyVar``, which ``coreToStgArgs`` drops completely. ``(<#)``, ``(<=#)``,
   and ``SizeSub#`` are wired-in ``PrimTyCon`` constructors of kind
   ``CONSTRAINT ZeroBitRep`` (representation ``VoidRep``), mirroring ``(~#)``
   in ``GHC.Builtin.WiredIn.Prim``:

   * Inside data constructors (for example, ``SCons``), ``GHC.Stg.Unarise``
     drops ``isZeroBitTy`` fields, so ``SList i a`` has the exact 2-word heap
     layout of ``[a]``.
   * Inside function lambdas, ``coreToStgArgs`` emits a zero-width
     ``sizeToken# :: VoidRep`` placeholder following ``Note [Coercion tokens]``
     in ``GHC.CoreToStg``, using zero registers while keeping ``f `seq` ()``
     from prematurely evaluating unreachable ``j <# Size0`` branches.
   * All size evidence terms are applications of wired-in zero-bit evidence
     ``Id`` combinators (``sizeReflLe#``, ``sizeZeroLe#``, ``sizeUpLt#``,
     ``sizeTransLe#``, ``sizeTransLt#``, ``sizeTransLtLe#``,
     ``sizeTransLeLt#``, ``sizeLtToLe#``, ``sizeUpMonoLe#``,
     ``sizeUpMonoLt#``, ``sizeLtUp#``, ``sizeUpLe#``, ``sizeMaxL#``,
     ``sizeMaxR#``, ``sizeMaxLubLe#``, ``sizeMaxLubLt#``, ``sizeSubRefl#``,
     ``sizeSubTrans#``, ``sizeSubFun#``, ``sizeSubDelay#``, ``sizeSubCov#``,
     ``sizeSubContra#``), which erase to ``sizeToken#``.

2. **Call-by-need sharing for** ``Delayed``.
   Compiling a coinductive tail as a plain re-entrant lambda
   ``\ @j (_ :: j <# i) -> body`` (``LFReEntrant``) loses thunk updates and
   turns ``fibs`` exponential. Instead, ``Delayed i f`` is an abstract lifted
   ``PrimTyCon`` with wired-in ``delay#`` and ``force#``. Because ``body`` has
   no runtime dependence on ``j`` or ``ev``, ``CoreToStg`` lowers:

   * ``delay# @i @f (\ @j ev -> body)`` to ``MkDelayed (let thunk = body[sizeToken#/ev] in thunk)``,
     where ``thunk`` is an ordinary updatable STG thunk (``LFThunk``);
   * ``force# @i @j _ d`` to ``case d of MkDelayed thunk -> thunk``.

   ``MkDelayed`` is in WHNF, so ``seq`` on ``Delayed Size0 f`` never forces
   ``thunk``. When forced, ``thunk`` updates in place; combined with top-level
   CAF sharing of ``fibs = /\i -> SCons 0 ...``, ``fibs`` executes in ``O(n)``
   time.

3. **Directional** ``coerceSize#`` **and Simplifier rules.**
   Because System FC coercions are symmetric (``SymCo``), ``coerceSize``
   compiles to a wired-in primop ``coerceSize# :: SizeSub# a b => a -> b``
   that ``CoreToStg`` lowers directly to ``x`` (zero runtime cost) after Core
   Lint and Simplification complete. To keep ``-O2`` optimizations intact, the
   Simplifier applies Core-Lint-preserving rules:

   * ``coerceSize# sizeSubRefl# x  ==>  x``
   * ``coerceSize# ev2 (coerceSize# ev1 x)  ==>  coerceSize# (sizeSubTrans# ev1 ev2) x``
   * Commuting ``coerceSize#`` into known constructor applications ``K @i @j ev args``
     and ``delay#``, preserving case-of-known-constructor and deforestation.
   * ``force# @i @j ev (delay# (\ @k ev' -> body))  ==>  body[j/k, ev/ev']``
     when ``force#`` is demanded.

4. **Core Lint, Demand Analysis, and Worker-Wrapper invariants.**
   * Core Lint rejects ``Size`` / ``ExtSize`` in runtime ``Id`` or
     ``DepFunTy`` binders, checks ``Nominal`` roles on size parameters,
     checks lazy recursive fields on ``CoinductiveData`` types, verifies
     ``sizeSubCov#``, ``sizeSubContra#``, and ``closeCo`` against
     ``tyConSizeVariances`` and ``DataFixpoint``, and confirms that no
     symmetry rule exists for ``SizeSub#``.
   * Demand analysis marks ``delay#`` strictly lazy so Worker-Wrapper and
     SpecConstr never float out or eagerly force delayed coinductive tails.
   * Worker-Wrapper preserves ``VoidRep`` ``(<#)`` / ``(<=#)`` lambdas via
     ``voidArgId`` when other arguments are absent.
   * ``Delayed`` fields are never unpacked in a way that strips the lifted
     WHNF boundary observable by ``seq``.

Interface (``.hi``) format and branch batching
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Development takes place on a dedicated ``sized-types`` branch with a **single
batched hiVersion bump** in ``GHC.Settings.Constants`` (no temporary
``ExtensibleFields`` section is needed). Because all size primitives and
evidence combinators are wired-in known-key ``TyCon`` and ``Id`` definitions,
``IfaceType``, ``IfaceCoercion``, and ``IfaceExpr`` require zero new
constructors.

Only three compact interface additions are needed:

1. ``IfaceData`` (``GHC.Iface.Syntax``) and ``AlgTyCon`` (``GHC.Core.TyCon``):
   * ``ifFixpoint :: DataFixpoint`` (``InductiveData | CoinductiveData``;
     1 bit).
   * ``ifSizeVariances :: [SizeVariance]`` (``SizeCovariant | SizeContravariant
     | SizeInvariant | SizeIrrelevant``; omitted when empty).
   * Serialized with a compact tag so ordinary inductive, non-sized datatypes
     add **zero extra bytes**. Included in the ``IfaceData`` ABI fingerprint
     in ``GHC.Iface.Recomp`` and stored explicitly to avoid import-time
     knot-tying black holes (matching ``ifUnary`` in ``IfaceClassBody``) and
     to support ``hs-boot`` / ``hsig`` files.
2. ``TotalityVerdict`` (``GHC.Types.Totality``):
   * Add ``VerdictProductive !TotalityProvenance`` as Binary tag byte ``5``,
     leaving existing tags ``0..4`` unchanged.
3. ``IfaceFamily`` (Phase 3, for ``{-# POSITIVE F #-}``):
   * Record checked parameter positivity and size-variance contracts on open
     type families, folded into the family ABI fingerprint.

Proposed Library Change Specification
-------------------------------------

Expose ``GHC.Size`` from ``ghc-internal`` / ``ghc-experimental`` (following
``GHC.TerminationMode`` in ``logical-equality.rst``)::

    -- Phase 1 (MVP)
    data Size                                      -- PrimTyCon :: Type
    type Size0   :: Size
    type SizeUp  :: Size -> Size
    type SizeMax :: Size -> Size -> Size

    type (<#)     :: Size -> Size -> CONSTRAINT ZeroBitRep
    type (<=#)    :: Size -> Size -> CONSTRAINT ZeroBitRep
    type SizeSub# :: forall {r :: RuntimeRep}. TYPE r -> TYPE r -> CONSTRAINT ZeroBitRep

    coerceSize :: forall {r :: RuntimeRep} (a :: TYPE r) (b :: TYPE r).
                  SizeSub# a b => a -> b

    data Delayed (i :: Size) (f :: Size %U -> Type)
    delay :: forall (i :: Size) (f :: Size %U -> Type).
             (forall (j :: Size). (j <# i) => f j) -> Delayed i f
    force :: forall (i :: Size) (j :: Size) (f :: Size %U -> Type).
             (j <# i) => Delayed i f -> f j

    newtype CoInf  (f :: Size %U -> Type) = CoInf  { unCoInf  :: forall (i :: Size). f i }
    type    IndInf (f :: Size %U -> Type) = exists (i :: Size). f i

    -- Phase 2 (optional Constraint-kinded wrappers)
    class (i <#  j) => SizeLt (i :: Size) (j :: Size)
    class (i <=# j) => SizeLe (i :: Size) (j :: Size)

    -- Phase 3 (two-kind ExtSize and Infty)
    data ExtSize                                   -- PrimTyCon :: Type
    type Fin   :: Size -> ExtSize
    type Infty :: ExtSize
    -- Generalized kinds: (<#) :: Size -> ExtSize -> CONSTRAINT ZeroBitRep
    --                    (<=#) :: ExtSize -> ExtSize -> CONSTRAINT ZeroBitRep
    closeCo :: forall (c :: ExtSize %U -> Type).
               (forall (i :: Size). c (Fin i)) -> c Infty

``%U`` on ``Delayed``, ``CoInf``, ``IndInf``, and ``closeCo`` follows Proposal
#242 (``-XUnsaturatedTypeFamilies``) so unmatchable type-level lambdas such as
``\j -> Stream j a`` are accepted directly.

Examples
--------

Example 1: ``mergeSort`` with size-preserving ``split``::

    {-# LANGUAGE DependentTypes, SizedTypes #-}

    data SList (i :: Size) a where
      SNil  :: forall (i :: Size) a. SList i a
      SCons :: forall (i :: Size) (j :: Size) a. (j <# i) => a -> SList j a -> SList i a

    split :: forall (i :: Size) a. SList i a -> (SList i a, SList i a)
    split SNil = (SNil, SNil)
    split (SCons @j x SNil) = (SCons @i @j x SNil, SNil)
    split (SCons @j x (SCons @k y xs)) =
      let (l, r) = split @k xs
      in (SCons @i @k x l, SCons @i @k y r)

    mergeSort :: forall (i :: Size) a. Ord a => SList i a -> [a]
    mergeSort SNil           = []
    mergeSort (SCons x SNil) = [x]
    mergeSort (SCons @j x (SCons @k y xs)) =
      let (l, r) = split @k xs
      in merge (mergeSort @j (SCons @j @k x l))
               (mergeSort @j (SCons @j @k y r))

    toSized :: [a] -> exists (i :: Size). SList i a
    toSized []     = Pack @Size0 SNil
    toSized (x:xs) = case toSized xs of
      Pack @j ys -> Pack @(SizeUp j) (SCons @(SizeUp j) @j x ys)

Example 2: ``Rose`` trees through higher-order ``map`` and ``filter``::

    data Rose (i :: Size) a where
      RNode :: forall (i :: Size) (j :: Size) a. (j <# i) => a -> [Rose j a] -> Rose i a

    roseMap :: forall (i :: Size) a b. (a -> b) -> Rose i a -> Rose i b
    roseMap f (RNode @j x ts) = RNode @i @j (f x) (map (roseMap @j f) ts)

    roseSize :: forall (i :: Size) a.
                (forall (k :: Size). Rose k a -> Bool) -> Rose i a -> Nat
    roseSize keep (RNode @j _ ts) =
      Succ (sumNat (map (roseSize @j keep) (filter (keep @j) ts)))

Example 3: ``fibs`` with ``O(n)`` call-by-need sharing and productive ``filterStep``::

    {-# COINDUCTIVE Stream #-}
    data Stream (i :: Size) a = SCons
      { shead :: a
      , stail :: Delayed i (\j -> Stream j a)
      }

    tailS :: forall (i :: Size) (j :: Size) a. (j <# i) => Stream i a -> Stream j a
    tailS s = force @i @j (stail s)

    zipWithS :: forall (i :: Size) a b c.
                (a -> b -> c) -> Stream i a -> Stream i b -> Stream i c
    zipWithS f xs ys = SCons
      (f (shead xs) (shead ys))
      (delay (\ @j -> zipWithS @j f (tailS @i @j xs) (tailS @i @j ys)))

    fibs :: forall (i :: Size). Stream i Natural
    fibs = SCons 0 (delay (\ @j ->
             SCons 1 (delay (\ @k ->
               zipWithS @k (+) (fibs @k) (tailS @j @k (fibs @j))))))

    {-# COINDUCTIVE StepStream #-}
    data StepStream (i :: Size) a
      = Emit a (Delayed i (\j -> StepStream j a))
      | Skip   (Delayed i (\j -> StepStream j a))

    filterStep :: forall (i :: Size) a. (a -> Bool) -> Stream i a -> StepStream i a
    filterStep p s
      | p (shead s) = Emit (shead s) (delay (\ @j -> filterStep @j p (tailS @i @j s)))
      | otherwise   = Skip           (delay (\ @j -> filterStep @j p (tailS @i @j s)))

Example 4: Compositional coinductive proofs (``bisimRefl`` and ``bisimTrans``)::

    headInf :: CoInf (\i -> Stream i a) -> a
    headInf (CoInf s) = shead (s @Size0)

    tailInf :: CoInf (\i -> Stream i a) -> CoInf (\i -> Stream i a)
    tailInf (CoInf s) = CoInf (\ @i -> tailS @(SizeUp i) @i (s @(SizeUp i)))

    {-# COINDUCTIVE Bisim #-}
    data Bisim (i :: Size) (xs :: CoInf (\k -> Stream k a)) (ys :: CoInf (\k -> Stream k a)) =
      Bisim
        { headEq    :: headInf xs :~: headInf ys
        , tailBisim :: Delayed i (\j -> Bisim j (tailInf xs) (tailInf ys))
        }

    bisimRefl :: forall (i :: Size) a (xs :: CoInf (\k -> Stream k a)). Bisim i xs xs
    bisimRefl = Bisim Refl (delay (\ @j -> bisimRefl @j))

    bisimTrans :: forall (i :: Size) a (xs ys zs :: CoInf (\k -> Stream k a)).
                  Bisim i xs ys -> Bisim i ys zs -> Bisim i xs zs
    bisimTrans (Bisim eq1 tl1) (Bisim eq2 tl2) =
      Bisim (trans eq1 eq2)
            (delay (\ @j -> bisimTrans @j (force @i @j tl1) (force @i @j tl2)))

In Phase 2, the bounded quantifier sugar simplifies constructor and helper
signatures to ``forall (j <# i). a -> SList j a -> SList i a``, and implicit
subtyping eliminates manual ``coerceSize`` calls (for example, in ``diffs`` or
``Delay`` ``bind``). In Phase 3, ``Stream Infty a`` and ``Bisim Infty xs ys``
replace ``CoInf (\i -> Stream i a)`` directly.

Example 5: "Unsafe safely" — zero-bounds-check, zero-copy mutable arrays::

    {-# LANGUAGE DependentTypes, LinearTypes, LogicalTypes, SizedTypes #-}

    -- Sized strict-inequality proof k < n in %L.
    data SLt (i :: Size) (k :: Nat) (n :: Nat) where
      SLtZero :: forall (i :: Size) (m :: Nat). SLt i Zero (Succ m)
      SLtSucc :: forall (i :: Size) (j :: Size) (k :: Nat) (m :: Nat).
                 (j <# i) => SLt j k m -> SLt i (Succ k) (Succ m)

    -- Recursive bounds and midpoint proofs live in %L.
    -- Core Lint checks termination via -XSizedTypes (no totality heuristics).
    weakenLt :: forall (i :: Size) (k :: Nat) (n :: Nat).
                (SLt i k n %L) -> SLt i k (Succ n)
    weakenLt SLtZero         = SLtZero
    weakenLt (SLtSucc @j p)  = SLtSucc @i @j (weakenLt @j p)

    halfLt :: forall (i :: Size) (k :: Nat) (n :: Nat).
              (SLt i k n %L) -> SLt i (half k) n
    halfLt SLtZero                        = SLtZero
    halfLt (SLtSucc @j SLtZero)           = SLtZero
    halfLt (SLtSucc @j (SLtSucc @j2 p))   =
      SLtSucc @i @j2 (weakenLt @j2 (halfLt @j2 p))

    -- Unchecked primop wrappers (readSmallArray# / writeSmallArray#)
    -- gated on a linear (%1) array handle and an erased logical (%0 %L) proof.
    {-# TRUSTED readUnchecked #-}
    readUnchecked
      :: forall (i :: Size) (k :: Nat) (n :: Nat) a.
         (MutArr n a %1) -> Idx k -> (SLt i k n %0 %L)
      -> (Ur a, MutArr n a)

    {-# TRUSTED writeUnchecked #-}
    writeUnchecked
      :: forall (i :: Size) (k :: Nat) (n :: Nat) a.
         (MutArr n a %1) -> Idx k -> a -> (SLt i k n %0 %L)
      -> MutArr n a

    -- Programmatic (%P) boundary: validate an untrusted slice once,
    -- then run a tight in-place (%1) loop with zero runtime bounds checks.
    updateHalfSlice
      :: forall (n :: Nat).
         Int -> Int -> (MutArr n Double %1)
      -> Either SliceError (MutArr n Double)
    updateHalfSlice lo hi arr = case checkSliceBounds lo hi arr of
      Left err -> Left err
      Right (CheckedSlice @i @k idx proof arr1) ->
        -- %P code calls %L sized proofs directly (%L ⊆ %P, i <: Infty).
        -- Passing `undefined` or a diverging %P loop in the %0 %L slot is
        -- rejected statically; the valid proof and all Size arguments erase.
        Right (go @i idx proof arr1)
      where
        -- stepDown decrements the runtime index and derives the erased (%0 %L)
        -- predecessor proof without forcing `p` at runtime.
        go :: forall (i :: Size) (k :: Nat).
              Idx k -> (SLt i k n %0 %L) -> (MutArr n Double %1)
           -> MutArr n Double
        go idx p a =
          case readUnchecked @i a (halfIdx idx) (halfLt @i p) of
            (Ur midVal, a1) ->
              let a2 = writeUnchecked @i a1 idx (midVal * 2.0) p
              in case stepDown idx p of
                   Nothing                -> a2
                   Just (Prev @j idx' p') -> go @j idx' p' a2

In Example 5, four extensions compose into a small trusted base with zero
runtime overhead:

* ``-XDependentTypes`` links the runtime index ``Idx k`` and array length
  ``MutArr n Double`` to the bounds proof ``SLt i k n``.
* ``-XLinearTypes`` (``%1``) enforces unique ownership of ``MutArr n Double``
  so ``writeUnchecked`` mutates in place without copying.
* ``-XLogicalTypes`` (``%0 %L``) erases the bounds proof at runtime and rejects
  ``undefined`` or partial ``%P`` terms in the proof slot.
* ``-XSizedTypes`` verifies recursive bounds, stride, and midpoint proofs such
  as ``weakenLt`` and ``halfLt`` directly in Core Lint, keeping Core totality
  heuristics out of the ``%L`` trusted computing base.

Because ``%L ⊆ %P`` (and ``i <: Infty`` under Phase 2–3 subtyping), ordinary
``%P`` code calls ``%L`` and sized functions directly at zero runtime cost.
The inner loop performs no bounds checks, forces no proofs, allocates no copies,
and erases every ``Size`` and ``SLt`` argument at compile time.

Effect and Interactions
-----------------------

* **Dependent types and unsaturated type families:** ``-XSizedTypes``
  uses ``%U`` arrows (Proposal #242) for type-level lambdas in ``Delayed`` and
  ``CoInf``, and ``ExistsTy`` (``exists``) for ``IndInf``. Open and closed
  type-level evaluation continues to treat ``Size`` parametrically and never
  branches on ``Size``.
* **Logical modality** (``-XLogicalTypes``, ``-XLogical``, ``-XLogicalData``): Mode
  separation isolates ``%P`` bottoms from ``%L`` sized code, while sized types
  supply modular termination and productivity evidence to ``GHC.Core.Termination``
  and ``reflectEq``.
* **Two-tier TCB reduction:** Once ``-XLogicalTypes`` and ``-XSizedTypes``
  both land, termination and productivity checking split into two tiers:

  * **Strict** ``%L`` **and Core-verifier TCB:** Logical bindings and
    Core-level logical verifiers (using normalization by evaluation per Abel,
    Vezzosi, and Winterhalter, ICFP 2017) accept only simple first-order
    structural decrease or Core-Lint-checked ``-XSizedTypes`` evidence.
    Brittle Core heuristics—``GHC.Tc.Gen.CallbackSubterms``, parametric
    callback subterm inference in ``GHC.Tc.Gen.Totality``, rebuilt-constructor
    and ``Acc`` higher-order subterm heuristics, and Phase 0 syntactic Core
    guardedness (``guardedCoinductiveScc``)—are retired from the ``%L``
    trusted computing base.
  * **Ordinary unsized Haskell** (``-Wnon-total`` / ``{-# TOTAL #-}``):
    Simple structural size-change checking remains active so existing unsized
    libraries (such as ``Nat``, ``List``, and ``dependent-base``) stay
    annotation-free.
* **StrictData and UNPACK:** Recursive fields of ``CoinductiveData``
  types must remain lazy; ``!`` is rejected and ``-XStrictData`` requires
  explicit ``~`` or ``Delayed``. Strict fields and ``UNPACK`` remain valid on
  inductive sized types because ``Size`` does not affect heap layout.
* **Data.Coerce and roles:** ``Size`` and ``ExtSize`` parameters are
  always ``Nominal``, preventing ``coerce`` from forging size decreases while
  preserving representational coercions on payload type parameters.
* **Pattern-match coverage (PMC):** Contradictory size constraints such as
  ``j <# Size0`` produce negative cycles in the size solver and mark branches
  inaccessible in PMC, matching GADT equality contradictions.
* **Rewrite rules:** Unverified user ``RULE`` pragmas on sized bindings disqualify
  them from ``{-# TOTAL #-}`` and ``%L`` certification, matching
  ``Note [Totality and rewrite rules]`` in ``GHC.Tc.Gen.Totality``.

Costs and Drawbacks
-------------------

* **User annotations:** ``-XSizedTypes`` is explicit and opt-in. Functions
  that want compositional termination or productivity beyond syntactic SCT and
  guardedness must carry ``Size`` indices.
* **Subtyping complexity in Phase 2:** Implicit size subtyping in
  ``tcSubType`` adds directional ``SizeSub#`` Wanted constraints during
  typechecking and requires careful interaction with Quick Look and
  impredicative instantiation. Staging explicit ``coerceSize`` first in
  Phase 1 isolates this risk.
* **Two-kind surface friction in Phase 3:** Adding ``ExtSize`` requires either
  writing ``Fin i`` or supporting invisible ``Fin`` embedding at ``ExtSize``
  slots. Keeping bounded ``Size`` as the core layer ensures the MVP pays none
  of this cost.
* **One coordinated hiVersion bump:** Extending ``IfaceData``,
  ``TotalityVerdict``, and ``IfaceFamily`` requires rebuilding boot libraries
  once on the ``sized-types`` branch.

Backward Compatibility
----------------------

Modules that do not use ``{-# COINDUCTIVE T #-}`` or ``-XSizedTypes`` are
unaffected. Existing datatypes default to ``InductiveData`` with empty size
variances and emit zero extra bytes in ``IfaceData``. Existing totality
verdict tags ``0..4`` remain unchanged. Ordinary Haskell programs retain lazy,
partial semantics.

Alternatives
------------

* **Module-wide** ``-XSized`` **and** ``-XSizedData`` **(rejected).**
  Global automatic size inference (``-XSized``) is fragile and unpredictable
  under dependent types, and incurred severe compile-time slowdowns in Coq
  (``CIC^*``; Chan, Li, and Bowman, JFP 2023) due to global constraint
  fixpoints. Unlike ``-XStrictData`` or ``-XLogicalData``, a module-wide
  ``-XSizedData`` default would silently change the kind and arity of every
  datatype, break ``Functor`` instances and importing modules, and become
  ambiguous on nested definitions such as ``data Rose a = Node a (List (Rose a))``.
  Explicit, opt-in ``(i :: Size)`` header parameters keep constraint solving
  local and fast (``O(|V| * |E|)``). As a clean ergonomic alternative in
  Phases 2–3, optional constructor-field sugar such as ``SList (< i) a``
  may abbreviate existential ``(j <# i) => SList j a`` fields on datatypes
  that already declare an explicit ``Size`` header parameter.
* **Single kind Size with Infty and** ``∞ < ∞`` **(Agda).**
  Causes logical inconsistency (Agda #1201, #1946, #3026). Even without
  ``∞ < ∞``, putting ``Infty`` inside ``Size`` forces a ``Bounded i``
  constraint on every function that uses ``i <# SizeUp i``. Keeping ``Size``
  strictly bounded (and adding ``ExtSize`` in Phase 3) avoids both defects.
* **Sub-kinding** ``Size< i <: Size`` **(Agda).**
  GHC has no sub-kinding and System FC coercions are symmetric. Uniform kind
  ``Size`` plus zero-bit ``(<#)`` constraints fits GHC's solver and Core Lint
  without changing kind unification.
* **Clocked / Guarded Cubical Type Theory** (``▷`` and clock quantification).
  Requires a modal context discipline and cubical path equality to realize
  full bisimilarity-as-equality. ``Delayed`` and ``CoInf`` capture the
  practical productivity benefits of ``▷`` and ``∀κ`` inside GHC's existing
  intensional System FC.
* **SMT-discharged termination measures (F* ``decreases``).**
  Delegates termination soundness to an external SMT solver. ``-XSizedTypes``
  checks explicit zero-bit evidence terms directly inside GHC's Core Lint.

Unresolved Questions
--------------------

1. **Invisible Fin embedding in Phase 3:** How should GHC's typechecker
   desugar bare ``i :: Size`` at an ``ExtSize`` argument position without
   conflicting with visible type applications (``@i`` vs. ``@(Fin i)``) and
   type-family injectivity?
2. **Mixed mutual inductive-coinductive SCCs:** What is the minimal syntactic
   cycle criterion in ``GHC.Tc.Gen.Totality`` for mutually recursive
   ``InductiveData`` and ``CoinductiveData`` types (for example, a coinductive
   stream of inductive rose trees whose nodes contain delayed streams)?
3. **Coinductive equality reflection:** Beyond finite observation prefixes,
   should ``-XLogicalTypes`` ever allow an opt-in coextensionality axiom
   lifting ``Bisim Infty xs ys`` to ``xs :~: ys``, or keep ``Bisim`` strictly
   distinct from nominal FC equality?
4. **Implicit subtyping and Quick Look:** Which higher-rank positions in
   ``tcSubType`` should defer implicit ``SizeSub#`` elaboration and require an
   explicit ``coerceSize`` annotation?

Implementation Plan
-------------------

All work lands on the dedicated ``sized-types`` branch with a single batched
``hiVersion`` bump. Every phase must pass ``-dcore-lint``, STG Lint, and Cmm
Lint at ``-O0`` and ``-O2``, plus full GHC testsuite regression checks.

1. **Phase 0: Coinductive pragma foundation** (``{-# COINDUCTIVE T #-}``).
   Add ``DataFixpoint`` to ``AlgTyCon`` and ``IfaceData``, insert
   ``Note [Coinductive datatypes and future SizedTypes]`` into
   ``GHC.Tc.Gen.Totality``, enforce strict positivity and lazy recursive
   fields, suppress inductive ``SizeChange`` subterm edges on
   ``CoinductiveData``, and implement syntactic guardedness emitting
   ``VerdictProductive``.
2. **Phase 1: Bounded SizedTypes MVP.**
   Add ``-XSizedTypes``, wired-in ``GHC.Size`` primitives (``Size``,
   ``Size0``, ``SizeUp``, ``SizeMax``, ``(<#)``, ``(<=#)``, ``SizeSub#``,
   ``coerceSize#``, ``Delayed``, ``delay#``, ``force#``, ``CoInf``,
   ``IndInf``, and ``size*#`` evidence ``Id`` combinators), ``Nominal`` size
   roles,
   uniform size-parameter and non-inspection checks, polarized size variance
   on ``AlgTyCon`` / ``IfaceData``, the local difference-constraint solver
   with PMC contradiction hooks, ``SizeChange`` integration, Core Lint checks,
   and ``CoreToStg`` lowering (``sizeToken#``, ``coerceSize#`` erasure, and
   ``Delayed`` updatable thunks). Verify ``mergeSort``, ``roseMap``/``roseSize``,
   ``fibs`` (confirming ``O(n)`` sharing at ``-O0`` and ``-O2``),
   ``filterStep``, and ``bisimTrans``; confirm rejection of Agda #1946, #2820,
   #3026, ``evens :: Stream i a -> Stream i a``, and ``coerce`` shrinking.
3. **Phase 2: Agda-aligned ergonomics.**
   * **Phase 2a (implemented):** Rigid-size implicit ``SizeSub#`` elaboration
     in ``GHC.Tc.Utils.Unify.tcSubType`` (``WpSizeCoerce`` wrapper desugaring
     to zero-cost ``coerceSize#``), keeping ``Coercible`` strictly nominal and
     zero overhead when ``-XSizedTypes`` is disabled.
   * **Phase 2b (follow-up):** Flexible size meta-variable solving via Agda's
     ``WarshallSolver`` all-pairs closure, ``forall (j <# i).`` /
     ``forall (j <=# i).`` surface sugar, Simplifier constructor-commuting
     rules for ``coerceSize#``, and optional boxed ``SizeLt`` / ``SizeLe``
     unary classes.
4. **Phase 3: ExtSize, Infty, and deep System DE integration.**
   * **Phase 3 core (implemented):** Two-kind size algebra (``ExtSize``,
     ``Fin``, ``Infty``), kind-generalized ``(<#)`` / ``(<=#)`` / ``Delayed``
     with kind restriction to ``{Size, ExtSize}``, unified Bellman-Ford solver
     with ``Infty <=# Fin t`` and ``j <# Fin Size0`` PMC contradiction checks,
     inductive ``Infty`` unfolding, typechecker- and Core-Lint-checked
     ``closeCo`` / ``closeCo#`` with identity STG lowering preserving ``O(n)``
     CAF sharing, and Phase 2a + Phase 3 implicit subtyping composition.
   * **System DE follow-ups:** Add checked ``{-# POSITIVE F #-}`` contracts on
     ``IfaceFamily``; connect ``VerdictTotal`` / ``VerdictProductive`` to
     ``GHC.Core.Termination`` and ``reflectEq``; enforce the two-tier TCB split
     by retiring brittle Core heuristics from ``%L``; support mixed mutual
     inductive-coinductive SCCs; and place ``Size`` / ``ExtSize`` in
     ``SizeUniv`` alongside System DE universe stratification.

References
----------

* Andreas Abel, *Polarized Subtyping for Sized Types*, Mathematical Structures
  in Computer Science 18(5):797–822, 2008.
* Andreas Abel, *Semi-continuous Sized Types and Termination*, Logical Methods
  in Computer Science 4(2:3), 2008.
* Andreas Abel, *MiniAgda: Integrating Sized and Dependent Types*, PAR 2010,
  EPTCS 43:14–28, 2010.
* Andreas Abel, *Type-Based Termination, Inflationary Fixed-Points, and Mixed
  Inductive-Coinductive Types*, FICS 2012, EPTCS 77:1–11, 2012.
* Andreas Abel and Brigitte Pientka, *Wellfounded Recursion with Copatterns:
  A Unified Approach to Termination and Productivity*, ICFP 2013; journal
  version *Well-founded recursion with copatterns and sized types*, JFP 26:e2,
  2016.
* Andreas Abel, Andrea Vezzosi, and Théo Winterhalter, *Normalization by
  Evaluation for Sized Dependent Types*, PACMPL 1(ICFP):33, 2017.
* Agda Soundness Issues: `#1201 <https://github.com/agda/agda/issues/1201>`_,
  `#1946 <https://github.com/agda/agda/issues/1946>`_,
  `#2820 <https://github.com/agda/agda/issues/2820>`_, and
  `#3026 <https://github.com/agda/agda/issues/3026>`_.
* Gilles Barthe, Maria João Frade, Eduardo Giménez, Luís Pinto, and Tarmo
  Uustalu, *Type-based termination of recursive definitions*, MSCS
  14(1):97–141, 2004.
* Jonathan Chan, Yufeng Li, and William J. Bowman, *Is Sized Typing for Coq
  Practical?*, JFP 33, 2023.
* John Hughes, Lars Pareto, and Amr Sabry, *Proving the Correctness of
  Reactive Systems Using Sized Types*, POPL 1996.
* Chin Soon Lee, Neil D. Jones, and Amir M. Ben-Amram, *The Size-Change
  Principle for Program Termination*, POPL 2001.
* Yiyun Liu and Stephanie Weirich, *Dependently-Typed Programming with Logical
  Equality Reflection* (System DE), PACMPL 7(ICFP), 2023.
* Jorge Luis Sacchini, *Type-Based Productivity of Stream Definitions in the
  Calculus of Constructions*, LICS 2013; *Well-Founded Sized Types in the
  Calculus of (Co)Inductive Constructions*, 2015.
* GHC Proposals: `#242 (Unsaturated Type Families) <https://ghc-proposals.readthedocs.io/en/latest/proposals/0242-unsaturated-type-families.html>`_,
  `#378 (Dependent Type Design) <https://ghc-proposals.readthedocs.io/en/latest/proposals/0378-dependent-type-design.html>`_,
  and local draft ``specs/logical-equality.rst``.

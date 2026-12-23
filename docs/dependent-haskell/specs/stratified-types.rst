Stratified universe polymorphism for logical Haskell
====================================================

.. highlight:: haskell
.. header:: Local proposal draft for the experimental dependent Haskell compiler.
.. sectnum::

.. note::

   **UNFINISHED**. GHC does not implement this proposal.

   **TODO** Decide which level inequalities follow from arbitrary Givens.
   Test a maximum on the right where neither bound follows on its own.

   **TODO** Prove that the projection rules in "Projection from equal types"
   are sufficient for consistency. The draft has only a sketch of a model.

   See ``DHCore.Dep.Stratified.Context`` and
   ``DHCore.Dep.Stratified.LowerBound`` in ``dependent-haskell-core`` for
   restricted models of level constraints.

.. contents::

Introduce ``-XStratifiedTypes``. This extension adds explicit predicative
universe polymorphism inside ``-XLogicalTypes`` (``ModeL``) while leaving
ordinary programmatic Haskell (``ModeP``, ``Type :: Type``) completely
untouched. It introduces an abstract index kind ``Level :: Type`` with
``L0``, ``LUp``, ``LMax``, and an unboxed zero-bit ordering constraint
``(<=#) :: Level -> Level -> CONSTRAINT ZeroBitRep`` solved by a join-semilattice
solver that mirrors ``-XSizedTypes`` (``GHC.Builtin.WiredIn.Size`` and
``GHC.Core.Size``). Logical types inhabit the stratified universe family
``U :: Level -> Type`` with ``U u :: U (LUp u)`` and ``Prop :: U L0``.
Explicit lifting ``ULift :: U u -> U (LMax u v)`` embeds smaller universes into
larger ones without adding implicit subtyping to System FC unification. A
``ModeP -> ModeL`` boundary guard prevents unstratified ``ModeP`` datatypes
that rely on ``Type :: Type`` from crossing into ``U u`` parameters.

Motivation
----------

In ``-XLogicalTypes``, logical consistency requires universe stratification:
even without general recursion and with strict positivity, an impredicative
self-typed universe ``Type :: Type`` admits Girard's paradox (Girard 1972) and
Hurkens' simplification (Hurkens 1995), inhabiting ``Void``.

GHC's current ``-XLogicalTypes`` prototype implements Variant A's fixed
two-level stratification in ``GHC.Core.Termination`` (``LogicalLevel``,
``logicalLevel0`` and ``logicalLevel1``; see ``logical-equality.rst``):

* ``L0`` holds small strictly positive datatypes (``Bool``, ``Nat``, ``Vec``)
  and functions between them.
* ``L1`` holds ``Type`` itself, Rank-1 polymorphic functions quantifying over
  ``L0`` types, and type-valued motives ``Nat %L -> Type``.

Fixed two-level stratification rejects four common patterns in formal
mathematics and reusable dependently typed libraries:

1. **Universe-polymorphic containers and algebraic structures.**
   A reusable ``Category``, ``Functor``, ``Adjunction``, or ``Monad`` library
   in ``%L`` must work uniformly over small sets (``U L0``), categories of
   small sets (``U (LUp L0)``), and functor categories at arbitrary levels
   ``u`` and ``v``. Fixed ``L0``/``L1`` forbids defining a single ``Category``
   that instantiates both to small discrete sets and to ``HaskCat @L0`` (the
   category of ``U L0`` types).
2. **Large eliminations and generic programming in ``%L``.**
   Computing a type of level ``u`` by recursion on a code (such as a generic
   ``Universe`` encoding, ``Printf``, or ``HList`` over a list of types in
   ``U u``) requires returning ``U u`` from a logical function and storing the
   resulting container in ``U (LUp u)``.
3. **Self-hosted metatheory and semantic models.**
   A semantic interpretation that quantifies over ``U u`` needs a higher
   universe by the product rule below. Fixed levels limit how far this
   construction can be iterated.
4. **Parity with Lean 4 and Agda without changing ordinary Haskell.**
   Lean 4 (``Sort u`` / ``Type u``; Carneiro 2019), Agda (``Set ℓ`` / ``Level``),
   and Rocq (``Type@{u}``; Sozeau and Tabareau, ITP 2014) all provide
   predicative universe polymorphism. Haskell needs the same expressiveness
   inside ``%L`` without forcing universe annotations on ordinary ``%P``
   packages in ``base`` or Hackage.

Why universe levels are not mode-order gaps
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Dependent Haskell already uses a mode preorder for termination (``%L <= %P``
in ``-XLogicalTypes``, extended with ``%NC`` in ``-XNonComputableTypes``) and
relevance. One might ask whether universe levels ``U L0, U L1, U L2, ...``
could be encoded as a chain of modes ``m0 <= m1 <= m2 <= ...`` inside an
adjoint mode theory instead of introducing an explicit ``Level`` index kind.

The design uses a separate level algebra for two reasons:

* **Mode shifts alter computational discipline, not size.** Each mode edge
  ``m <= n`` introduces an adjoint shift pair that governs structural rules,
  erasure, or evaluation effects. Encoding a universe tower as a chain of
  modes conflates logical size stratification with modal phase transitions.
* **No algebraic join or level polymorphism.** Universe polymorphism requires
  schematic quantification over level variables ``u, v :: Level`` and a binary
  join ``LMax u v`` for dependent products ``Pi (x :: A) -> B`` where
  ``A :: U u`` and ``B :: U v``. The existing mode preorder has no such
  variables or operations.

Universe levels are therefore orthogonal to the termination mode preorder,
just as ``Size`` in ``-XSizedTypes`` is orthogonal to termination modes.

Why the solver mirrors ``-XSizedTypes``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The algebraic structure ``(Level, L0, LUp, LMax, <=#)`` is a join-semilattice
with a bottom element ``L0`` and an injective successor ``LUp``. The proposed
implementation borrows the local solver architecture from ``-XSizedTypes``
in ``GHC.Core.Size`` and ``GHC.Tc.Solver.Irred``:

* ``Level`` is a wired-in abstract ``PrimTyCon`` of kind ``Type`` with no
  runtime constructors, mandatory ``Nominal`` role, and parametric
  non-inspection by type families and ``Typeable``.
* ``(<=#)`` is an unboxed zero-bit constraint of kind
  ``Level -> Level -> CONSTRAINT ZeroBitRep`` backed by wired-in zero-bit
  evidence combinators that erase to a zero-width token in ``GHC.CoreToStg``.
* Difference bounds between shifted atoms fit a weighted directed graph.
  Bellman-Ford can detect inconsistent cycles such as ``LUp u <=# u`` in
  this fragment.

The proof-producing treatment of maxima and the cost of solving a full set
of level constraints remain open. The proposed graph is local to a set of
constraints and can reuse zero-bit evidence from the existing interface
design.

Proposed Change Specification
-----------------------------

Level algebra and entailment
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``-XStratifiedTypes`` introduces the abstract index kind ``Level`` and its
constructors in ``GHC.Internal.Level`` (re-exported by ``GHC.Level``)::

    data Level                                       -- PrimTyCon :: Type
    type L0   :: Level                               -- Bottom level 0
    type LUp  :: Level -> Level                      -- Injective successor u + 1
    type LMax :: Level -> Level -> Level             -- Join max(u, v)

    type LevelLe# :: Level -> Level -> CONSTRAINT ZeroBitRep
    type (<=#)    :: Level -> Level -> CONSTRAINT ZeroBitRep  -- alias for LevelLe#

Because ``GHC.Size`` also exports ``(<=#)`` over ``Size`` and ``ExtSize``,
modules that import both ``GHC.Size`` and ``GHC.Level`` either qualify
``Level.(<=#)`` or write ``LevelLe#``.

**Normal form for ``Level`` expressions.** Every expression of kind ``Level``
denotes a natural number under any assignment of natural numbers to free
``Level`` variables. Every ``Level`` term normalizes canonically to a finite
join of shifted atoms ``max(c0, v1 + c1, ..., vk + ck)`` where ``c0 >= 0``,
each ``vi`` is a distinct ``Level`` ``TyVar``, and ``ci >= 0`` counts nested
``LUp`` applications. Take ``c0`` to be the value when all variables are
zero, so ``max(0, v + 1)`` and ``max(1, v + 1)`` have the same normal form.
This algebra is a fragment of Lean's level language, which also has
``imax`` for impredicative products. ``GHC.Core.TyCo.Compare``
and ``GHC.Core.Unify`` normalize ``Level`` terms under the associative,
commutative, idempotent, and distributive semilattice laws:

.. code-block:: text

    LMax u u                === u
    LMax u v                === LMax v u
    LMax (LMax u v) w       === LMax u (LMax v w)
    LMax L0 u               === u
    LMax (LUp u) (LUp v)    === LUp (LMax u v)
    LMax u (LUp u)          === LUp u

This canonical normalization ensures that ``U (LMax u v)`` unifies directly
with ``U (LMax v u)`` and ``U (LMax L0 u)`` unifies with ``U u`` without
manual casts.

**Entailment rules for ``(<=#)``.** The level solver in ``GHC.Core.Level``
(invoked from ``GHC.Tc.Solver.Irred`` parallel to ``trySizeSolver``) implements
the following sound rules:

.. code-block:: text

    (L-Refl)     ------------------------      (L-Zero)     ------------------------
                 G |- u <=# u                               G |- L0 <=# u

    (L-Up)       ------------------------      (L-Trans)    G |- u <=# v   G |- v <=# w
                 G |- u <=# LUp u                           ---------------------------
                                                            G |- u <=# w

    (L-UpMono)   G |- u <=# v                  (L-UpCancel) G |- LUp u <=# LUp v
                 ---------------------------                ---------------------------
                 G |- LUp u <=# LUp v                       G |- u <=# v

    (L-MaxL)     ---------------------------   (L-MaxR)     ---------------------------
                 G |- u <=# LMax u v                        G |- v <=# LMax u v

    (L-MaxLub)   G |- u <=# w   G |- v <=# w
                 ---------------------------
                 G |- LMax u v <=# w

A bound ``a + c1 <= b + c2`` between shifted atoms is a difference
constraint. Bellman-Ford checks the resulting graph for negative cycles
in ``O(|V| * |E|)`` with all vertices initially reachable. This bound
covers one run. The implementation must justify each inferred constraint
with zero-bit ``level*#`` evidence.

A maximum on the left gives a conjunction of bounds. A maximum on the
right can give a disjunction. As a regression test, ``LUp L0 <=# LMax u v``
holds at ``(u, v) = (1, 0)`` and ``(0, 1)``, and fails at ``(0, 0)``. A
solver must not require both bounds or pick one disjunct as a consequence
of this Given. Leave a Wanted unresolved unless the implemented rules
derive it. Complete entailment under arbitrary Givens remains open.

Stratified universe family ``U :: Level -> Type``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Inside ``ModeL`` (``-XLogicalTypes`` with ``-XStratifiedTypes``), the wired-in
primitive type constructor ``U`` stratifies logical types::

    type U :: Level -> Type

In programmatic Core (``%P``), ``U u`` has kind ``Type`` so Core Lint's
top-level sort invariant remains uniform. Inside the logical judgment
(``GHC.Tc.Gen.HsType``, ``GHC.Core.Termination``, and ``GHC.Core.Lint``),
``U`` obeys six formation rules:

1. **Universe hierarchy (no ``U u :: U u``).**
   For every ``u :: Level``::

       U u :: U (LUp u)

   A logical judgment never derives ``U u :: U u``. Self-typing requires
   solving ``LUp u <=# u``, which is insoluble.
2. **Dependent products (``Pi`` / ``->`` / ``forall`` / ``foreach``).**
   If ``A :: U u`` and ``x :: A |- B :: U v``, then::

       (A %L -> B)               :: U (LMax u v)
       (forall (x %L :: A). B)   :: U (LMax u v)
       (forall (x %L :: A) -> B) :: U (LMax u v)
       (foreach (x %L :: A) -> B):: U (LMax u v)

   Note that when ``A = U u`` (so ``A :: U (LUp u)``) and ``B :: U u``, the
   polymorphic type ``forall (a :: U u). B`` lives in
   ``U (LMax (LUp u) u) === U (LUp u)``, preserving predicativity.
3. **Schematic level quantification (no impredicative ``forall (u :: Level)`` in ``U v``).**
   Top-level declarations, datatypes, and signatures may quantify over level
   parameters ``forall (u :: Level). ...``. Level variables inhabit a
   dedicated non-cumulative index sort ``LevelUniv`` (parallel to ``SizeUniv``
   in ``sized-types.rst``). A type ``forall (u :: Level). B`` is **not** an
   element of ``U v`` for any ``v :: Level``; it lives strictly above all
   ``U v`` (corresponding to Agda's ``Setω`` / schematic definition-level
   polymorphism in Lean 4). Allowing ``(forall (u :: Level). U u -> U u) :: U L0``
   would reintroduce impredicativity and break normalization.
4. **Impredicative ``Prop`` at the base (with ``-XPropTypes``).**
   When ``-XPropTypes`` is enabled::

       Prop :: U L0

   Quantifying over ``A :: U u`` (at any level ``u``) into ``B :: Prop`` stays
   in ``Prop :: U L0``, matching Lean 4's ``Sort 0`` and Rocq's ``SProp``.
5. **Logical algebraic datatypes.**
   A logical datatype declaration ``data D (u :: Level) ... :: ... -> U u``
   must satisfy strict positivity (``GHC.Core.Positivity``) and level bounds:
   every constructor field type ``F`` and every existential/retained binder
   kind ``K`` of ``D`` must satisfy ``F :: U v`` with ``v <=# u`` entailed by
   the declaration's ``Level`` context (or ``F :: Prop`` when ``-XPropTypes``
   is active). For a datatype whose header omits a fixed ``u``, GHC infers the
   least ``LMax`` expression over its field levels. This rule does not limit
   the kinds of the parameters. "Projection from equal types" below limits
   what an equality between two such datatypes proves about its parameters.
6. **Strong ``Sigma`` rule.**
   For a strong dependent pair ``Sigma (x :: A) (B x)`` (``GHC.Sigma.Sigma``,
   supporting ``fst`` and ``snd`` projections) with ``A :: U u`` and
   ``x :: A |- B x :: U v``::

       Sigma A B :: U (LMax u v)

   In particular, when a strong ``Sigma`` quantifies over a universe itself
   (``A = U u``, so ``A :: U (LUp u)``), ``Sigma (a :: U u) (B a)`` inhabits
   ``U (LMax (LUp u) v)``—strictly at least ``U (LUp u)`` and **never**
   ``U u``. Hook and Howe (1986) proved that placing strong ``Sigma`` over a
   universe inside the same universe is equivalent in strength to
   ``Type :: Type`` in their system with dependent products, admitting
   Girard's paradox. This formation rule rejects that impredicative strong
   pair. The separate ``ExistsP`` elimination wall must preserve the weak
   existential.

Projection from equal types
~~~~~~~~~~~~~~~~~~~~~~~~~~~

GHC treats each datatype constructor as injective. A Given
``D f ~# D g`` gives ``f ~# g`` through ``SelCo``, for a parameter of any
kind. Together with an impredicative ``Prop``, this projection proves
``FalseP``. The proof needs only a datatype in ``U L0`` that has a parameter
of kind ``U L0 -> Prop``. Rule 5 accepts this datatype. See "Projection from
equal propositions and types" in ``prop-types.rst`` for the proof.

Lean, Rocq, and Agda do not supply this projection as an axiom. Agda has it
only as an option. This draft keeps it where the parameter is small enough
for the universe of the datatype, and removes it elsewhere.

A kind ``K`` is *bounded at* ``u`` if one of these conditions holds:

* ``K :: U v`` with ``v <=# u``. Examples at ``L0`` are ``Nat``, ``Prop``, and
  ``Prop -> Prop``.
* ``K`` is ``U v`` with ``v <=# u``.
* ``K`` is a function kind or a dependent function kind from ``A`` to ``K'``,
  where ``A :: U v`` with ``v <=# u``, and ``K'`` is bounded at ``u``.

In ``%L`` and ``%NC`` code, a nominal equality between two types in ``U u``
has only these projections:

1. **Constructors.** ``SelCo`` on ``T a1 ... an ~# T b1 ... bn`` gives
   ``ai ~# bi`` only if the kinds of ``ai`` and ``bi`` are bounded at ``u``.
   The rule applies to datatypes, newtypes, data families, and class
   constraints. A class constraint has the level of its dictionary datatype.
   The rule also applies to a representational equality, because a
   parameter with role ``Nominal`` gives a nominal equality there.
2. **Function types.** Equal function types and quantified types in ``U u``
   give equal domains and codomains. Rule 2 already bounds the levels of
   both parts by ``u``.
3. **Other applications.** ``LRCo`` does not apply to ``t a ~# s b`` when the
   result kind is a universe. It can give neither ``t ~# s`` nor
   ``a ~# b``. The equality ``t ~# s`` alone is sufficient for the paradox.
   See the datatype ``E`` in ``prop-types.rst``.
4. **Type families.** An equation must have a wildcard at each position of a
   type pattern that has no projection. Otherwise the equation
   ``Arg (D f) = f`` gives the projection by congruence. Apartness must treat
   these positions as it treats the arguments of a type family application.
   An injectivity annotation must pass the same check.

The consequences for common datatypes are as follows:

* ``List (a :: U u)``, ``Vec (n :: Nat) (a :: U u)``, and
  ``Sigma (a :: U u) (b :: a -> U v)`` project to all their parameters.
* ``Fix``, ``Compose``, and ``StateT s m`` keep their levels. They do not
  project to a parameter of kind ``U u -> U u``, because ``U u`` itself is in
  ``U (LUp u)``.
* ``Proxy (a :: k) :: U L0`` projects to ``a`` at ``k = Nat`` and at
  ``k = U L0``. It does not project to ``a`` at ``k = U L0 -> Prop``.

Promoted data constructors, such as ``S`` and ``(:)``, keep their projections.
Their result kind is a datatype, and rule 5 bounds their fields. The
restrictions for proofs in ``prop-types.rst`` apply to them separately.

A Wanted ``D f ~# D g`` can still reduce to ``f ~# g``, because congruence
gives the converse. The solver must first try the Givens that match the
complete equality. This is the same order that GHC uses for newtypes at
representational role. Code in ``%P`` keeps all projections. The
``ModeP -> ModeL`` guard must check the equations of an imported type family
against condition 4.

A set-theoretic sketch supports the definition. Interpret a type in ``U u``
as a code that contains its constructor name and the parameters with a
bounded kind. If the universe for ``u`` is an inaccessible stage, each such
parameter is an element of that stage, and the code is also an element. A
function from a universe to itself is too large for this code. The sketch is
not a proof. It does not yet interpret type families or coercions.

Explicit universe lifting (``ULift``)
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Following Lean 4 (Carneiro 2019), ``-XStratifiedTypes`` uses explicit lifting
rather than implicit universe cumulativity in its core design::

    type ULift :: forall (u :: Level) (v :: Level). U u -> U (LMax u v)
    data ULift @u @v a = MkULift a

    unULift :: forall (u :: Level) (v :: Level) (a :: U u).
               ULift @u @v a -> a
    unULift (MkULift x) = x

The lift preserves the payload type and requires no subtyping rule between
universes. For example, ``ULift @L0 @u a :: U u`` because
``LMax L0 u === u``.

Use a data constructor for the logical lift. If the two universe levels
are distinct FC kinds, applying ``KindCo`` to an ordinary System FC newtype
axiom across those kinds would equate them nominally. For a lift from
``L0`` to ``LUp L0``, a kind cast could then place ``U L0`` in
``U L0``. The implementation must preserve the logical universe check
independently of the runtime representation. A runtime-transparent
implementation remains open.

``ModeP -> ModeL`` boundary guard
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Ordinary programmatic Haskell (``ModeP``) retains ``Type :: Type`` without any
universe-level annotations. When a declaration defined in a ``ModeP`` module
(such as ``base`` or ``dependent-libraries``) crosses into a ``ModeL``
signature or instantiates a ``U u`` type parameter, GHC enforces the
``ModeP -> ModeL`` boundary guard (generalizing
``GHC.Core.Termination.checkLogicalTypePredicative``):

1. **Automatic promotion of small, strictly positive ``ModeP`` datatypes.**
   Closed, strictly positive, predicative ``ModeP`` datatypes (such as
   ``Bool``, ``Nat``, ``Maybe``, ``Either``, ``[]``, and ``Vec``) pass
   on-demand stratification checking with zero source edits: ``Bool`` checks
   at ``U L0``, and ``Maybe :: Type -> Type`` checks uniformly as
   ``forall (u :: Level). U u -> U u``.
2. **Rejection of impredicative ``ModeP`` datatypes.**
   Any ``ModeP`` datatype that exploits ``Type :: Type`` impredicativity—for
   example::

       data Dyn = forall (a :: Type). MkDyn a
       data PolyBox = MkPolyBox (forall (a :: Type). a -> a)
       data HurkensU = ...  -- impredicative self-encoding

   fails the boundary guard and cannot instantiate a ``(a :: U u)`` parameter
   or appear as a field of a ``U u`` datatype (proposed diagnostic
   ``TcRnImpredicativeModePCrossing``).
3. **One-way embedding ``U u -> Type``.**
   Every ``U u`` type embeds transparently into ``ModeP``'s ``Type`` at zero
   runtime cost (``%L <= %P``). Programmatic code can call universe-polymorphic
   ``%L`` libraries directly without enabling ``-XStratifiedTypes``.

Source syntax and scope
~~~~~~~~~~~~~~~~~~~~~~~

1. ``-XStratifiedTypes`` implies ``-XLogicalTypes``,
   ``-XStandaloneKindSignatures``, and ``-XPolyKinds``.
2. **Parametric non-inspection of ``Level``.** Closed and open type families
   must not pattern-match on ``Level`` expressions. ``Level`` has no term
   constructors, no ``Typeable`` discrimination, and no runtime reflection.
3. **Mandatory ``Nominal`` role.** Role inference in ``GHC.Tc.TyCl.Utils``
   forces role ``Nominal`` on every ``Level`` parameter of every datatype and
   newtype (blocking ``Data.Coerce.coerce`` from coercing ``U (LUp u)`` to
   ``U u`` by representational coercion on the parameter). Nominal
   decomposition also has to respect level conversion. For example,
   ``LMax L0 (LUp L0)`` and ``LMax (LUp L0) (LUp L0)`` denote the same level.
   Projecting nominal equality of their first arguments would equate
   ``L0`` with ``LUp L0``. The representation of ``LMax`` must prevent such
   projection and prevent unification and apartness from using it. See GHC
   Proposal #242 for the matchability distinction.
4. **Relationship to ``Type`` inside ``-XStratifiedTypes``.** In a module with
   ``-XStratifiedTypes``, writing ``U L0``, ``U u``, ``U (LUp u)`` selects
   explicit stratified universes in ``ModeL``. Bare ``Type`` in a ``%L``
   signature continues to use Variant A's inferred level checking (defaulting
   to ``U L0`` for small monotypes or a fresh schematic level variable when
   unambiguous), while bare ``Type`` in ``%P`` signatures retains ordinary
   unstratified ``TYPE LiftedRep``.

Proposed Library Change Specification
-------------------------------------

Expose ``GHC.Level`` from ``ghc-internal`` / ``ghc-experimental`` (following
``GHC.Internal.Size``)::

    module GHC.Level
      ( Level
      , L0
      , LUp
      , LMax
      , LevelLe#
      , type (<=#)
      , U
      , ULift (..)
      , unULift
      , PUnit (..)
      , PEmpty
      , PProd (..)
      , PSum (..)
      ) where

    -- | Abstract kind of predicative universe levels (no runtime values).
    data Level

    type L0   :: Level
    type LUp  :: Level -> Level
    type LMax :: Level -> Level -> Level

    type LevelLe# :: Level -> Level -> CONSTRAINT ZeroBitRep
    type (<=#)    = LevelLe#

    -- | Stratified predicative universe of lifted logical types at level @u@.
    type U :: Level -> Type

    -- | Explicit lift from @U u@ to @U (LMax u v)@.
    type ULift :: forall (u :: Level) (v :: Level). U u -> U (LMax u v)
    data ULift @u @v a = MkULift a
    type role ULift nominal nominal representational

    unULift :: forall (u :: Level) (v :: Level) (a :: U u).
               ULift @u @v a -> a
    unULift (MkULift x) = x

    -- | Universe-polymorphic unit, empty, product, and sum datatypes.
    type PUnit :: forall (u :: Level). U u
    data PUnit = MkPUnit

    type PEmpty :: forall (u :: Level). U u
    data PEmpty

    type PProd :: forall (u :: Level) (v :: Level). U u -> U v -> U (LMax u v)
    data PProd a b = MkPProd a b

    type PSum :: forall (u :: Level) (v :: Level). U u -> U v -> U (LMax u v)
    data PSum a b = PInl a | PInr b

Examples
--------

Example 1: Universe-polymorphic ``Category``, ``Functor``, and ``Adjunction``::

    {-# LANGUAGE DependentTypes, LogicalTypes, OverloadedRecordDot,
                 PropTypes, StratifiedTypes #-}

    import Data.Prop (Prop, EqP (..))
    import GHC.Level

    -- | A category with objects in U u and hom-sets in U v.
    -- Because obj :: U u has kind U (LUp u) and hom has kind U (LMax u (LUp v)),
    -- Category u v inhabits U (LMax (LUp u) (LUp v)).
    type Category :: forall (u :: Level) (v :: Level). U (LMax (LUp u) (LUp v))
    data Category u v = MkCategory
      { obj   :: U u
      , hom   :: obj %L -> obj %L -> U v
      , cid   :: forall (a :: obj). hom a a
      , ccomp :: forall (a :: obj) (b :: obj) (c :: obj).
                 hom b c %L -> hom a b %L -> hom a c
      , idL   :: forall (a :: obj) (b :: obj) (f :: hom a b).
                 EqP (ccomp cid f) f
      , idR   :: forall (a :: obj) (b :: obj) (f :: hom a b).
                 EqP (ccomp f cid) f
      , assoc :: forall (a :: obj) (b :: obj) (c :: obj) (d :: obj)
                        (h :: hom c d) (g :: hom b c) (f :: hom a b).
                 EqP (ccomp h (ccomp g f)) (ccomp (ccomp h g) f)
      }

    -- | The category HaskCat @u of logical U u types and %L functions.
    -- Objects live in U (LUp u) and morphisms live in U u.
    haskCat :: forall (u :: Level). Category (LUp u) u
    haskCat = MkCategory
      { obj   = U u
      , hom   = \a b -> a %L -> b
      , cid   = \ @a x -> x
      , ccomp = \ @a @b @c g f x -> g (f x)
      , idL   = ReflP
      , idR   = ReflP
      , assoc = ReflP
      }

    -- | A functor between categories at independent universe levels.
    type Functor :: forall (u1 :: Level) (v1 :: Level) (u2 :: Level) (v2 :: Level).
                    Category u1 v1 -> Category u2 v2
                 -> U (LMax (LMax u1 u2) (LMax v1 v2))
    data Functor c d = MkFunctor
      { fObj  :: c.obj %L -> d.obj
      , fMap  :: forall (a :: c.obj) (b :: c.obj).
                 c.hom a b %L -> d.hom (fObj a) (fObj b)
      , fId   :: forall (a :: c.obj). EqP (fMap (c.cid @a)) (d.cid @(fObj a))
      , fComp :: forall (a :: c.obj) (b :: c.obj) (x :: c.obj)
                        (g :: c.hom b x) (f :: c.hom a b).
                 EqP (fMap (c.ccomp g f)) (d.ccomp (fMap g) (fMap f))
      }

    -- | An adjunction F -| G between universe-polymorphic functors.
    type Adjunction :: forall (u1 :: Level) (v1 :: Level) (u2 :: Level) (v2 :: Level)
                              (c :: Category u1 v1) (d :: Category u2 v2).
                       Functor c d -> Functor d c
                    -> U (LMax (LMax u1 u2) (LMax v1 v2))
    data Adjunction c d f g = MkAdjunction
      { toAdj   :: forall (a :: c.obj) (b :: d.obj).
                   d.hom (f.fObj a) b %L -> c.hom a (g.fObj b)
      , fromAdj :: forall (a :: c.obj) (b :: d.obj).
                   c.hom a (g.fObj b) %L -> d.hom (f.fObj a) b
      , leftInv :: forall (a :: c.obj) (b :: d.obj) (h :: d.hom (f.fObj a) b).
                   EqP (fromAdj (toAdj h)) h
      , rightInv :: forall (a :: c.obj) (b :: d.obj) (k :: c.hom a (g.fObj b)).
                    EqP (toAdj (fromAdj k)) k
      }

Example 2: ``Tripos`` over a universe-polymorphic ``Category`` using ``ULift``
and ``Prop``::

    {-# LANGUAGE DependentTypes, LogicalTypes, OverloadedRecordDot,
                 PropTypes, StratifiedTypes #-}

    import Data.Prop (Prop)
    import GHC.Level

    -- | A Prop-valued indexed preorder (tripos core) over a category C.
    -- Predicate fibers live in U w while entailment lives in Prop :: U L0.
    type Tripos :: forall (u :: Level) (v :: Level) (w :: Level).
                   Category u v -> U (LMax u (LMax v (LUp w)))
    data Tripos @u @v @w c = MkTripos
      { pred    :: c.obj %L -> U w
      , entails :: forall (a :: c.obj). pred a %L -> pred a %L -> Prop
      , reindex :: forall (a :: c.obj) (b :: c.obj).
                   c.hom a b %L -> pred b %L -> pred a
      , genObj  :: c.obj
      , genPred :: pred genObj
      }

    -- | Canonical Prop tripos over HaskCat @u:
    -- Prop :: U L0 lifts to genObj :: U u via ULift @L0 @u Prop.
    propTripos :: forall (u :: Level). Tripos @(LUp u) @u @u (haskCat @u)
    propTripos = MkTripos
      { pred    = \a -> a %U -> Prop
      , entails = \ @a p q -> forall (x :: a). p x -> q x
      , reindex = \ @a @b f q x -> q (f x)
      , genObj  = ULift @L0 @u Prop
      , genPred = \s -> unULift s
      }

Example 3: Rejected impredicative definitions and ``ModeP`` boundary checks::

    -- REJECTED: U u cannot inhabit U u (insoluble constraint LUp u <=# u).
    -- badSelf :: forall (u :: Level). U u
    -- badSelf = U u

    -- REJECTED (Hook-Howe): strong Sigma over U u cannot inhabit U u.
    -- type BadSigma :: forall (u :: Level). U u
    -- data BadSigma @u = forall (a :: U u). MkBadSigma a

    -- REJECTED (TcRnImpredicativeModePCrossing): ModeP Dyn cannot instantiate U L0.
    -- useDyn :: forall (u :: Level) (a :: U u). a %L -> a
    -- badCall = useDyn @L0 (MkDyn True)

Effect and Interactions
-----------------------

* **Logical modality (``-XLogicalTypes``, ``-XLogical``).** ``-XStratifiedTypes``
  generalizes Variant A's fixed ``L0``/``L1`` stratification in
  ``GHC.Core.Termination`` to arbitrary algebraic levels. Every module checked
  under Variant A continues to check unchanged because ``L0`` maps to ``U L0``
  and ``L1`` maps to ``U (LUp L0)``.
* **Proof-irrelevant propositions (``-XPropTypes``).** ``Prop :: U L0`` occupies
  the bottom of the hierarchy and stays impredicative across all ``U u``.
* **Non-computable classical mode (``-XNonComputableTypes``).** ``%NC``
  definitions obey the exact same ``U u`` stratification as ``%L`` (preventing
  Girard's paradox inside ``%NC``), so ``choice :: forall (u :: Level) (a :: U u). Squash a %NC -> a``
  is universe-polymorphic across all ``u :: Level``.
* **Sized types (``-XSizedTypes``).** ``Size`` and ``ExtSize`` inhabit
  ``SizeUniv``, disjoint from ``LevelUniv`` and ``U u``. Quantifying
  ``forall (i :: Size). T i`` leaves the universe level of ``T`` unchanged.
* **Ordinary Haskell (``ModeP``).** Programmatic modules keep ``Type :: Type``
  and incur zero compile-time or runtime cost. ``U u`` erases to ordinary
  ``TYPE LiftedRep`` in STG.
* **``Data.Coerce`` and roles.** ``Level`` parameters always have role
  ``Nominal``. A representational coercion on the payload of
  ``ULift @u @v`` must preserve the logical universe of the payload and
  satisfy the logical coercion checks. Both level arguments remain nominal.
* **Separate compilation.** Interfaces serialize ``Level`` expressions and
  ``U`` applications using standard ``IfaceType`` constructors, plus a cached
  predicative-level summary on ``IfaceData`` to avoid re-scanning transitive
  imports at the ``ModeP -> ModeL`` boundary.

Core, System FC, Interface, and Codegen Design
----------------------------------------------

Following ``-XSizedTypes`` (``GHC.Builtin.WiredIn.Size`` and ``GHC.Core.Size``),
``-XStratifiedTypes`` adds **zero new constructors** to ``GHC.Core.Expr``,
``GHC.Core.TyCo.Rep.Type``, or ``GHC.Core.Coercion``:

1. **Wired-in primitives (``GHC.Builtin.WiredIn.Level``).**
   Wire in ``Level``, ``L0``, ``LUp``, ``LMax``, ``LevelLe#``, ``U``,
   ``ULift``, and zero-bit evidence ``Id`` combinators (``levelToken#``,
   ``levelRefl#``, ``levelZero#``, ``levelUp#``, ``levelTrans#``,
   ``levelUpMono#``, ``levelUpCancel#``, ``levelMaxL#``, ``levelMaxR#``,
   ``levelMaxLub#``) owned by ``GHC.Internal.Level``.
2. **Canonical level normalization (``GHC.Core.Level``,
   ``GHC.Core.TyCo.Compare``, ``GHC.Core.Unify``).**
   Implement ``normLevel :: Type -> LevelNF`` representing
   ``max(c0, v1 + c1, ..., vk + ck)`` as a sorted map from ``TyVar`` to
   ``Int`` plus constant offset ``c0``. Update ``eqType``, ``tcEqType``,
   ``nonDetCmpType``, ``TypeMap``, and ``tcUnifyTy`` to compare ``Level``
   expressions by their canonical normal form.
3. **Semilattice solver (``GHC.Core.Level``, ``GHC.Tc.Solver.Irred``).**
   Add ``tryLevelSolver`` next to ``trySizeSolver`` in ``GHC.Tc.Solver.Irred``.
   Build a weighted graph from the difference bounds justified by the
   ``Given`` ``LevelLe#`` constraints. Use Bellman-Ford for this subproblem,
   retain evidence for inferred bounds, and flag inconsistent cycles.
   A right-hand maximum does not in general justify an edge to either
   operand.
4. **Core Lint and ``GHC.Core.Termination``.**

   * Generalize ``LogicalLevel`` and ``checkLogicalTypePredicative`` in
     ``GHC.Core.Termination`` from two-level ``L0``/``L1`` to algebraic
     ``Level`` expressions.
   * Verify in ``GHC.Core.Lint`` that ``Level`` never appears in runtime ``Id``
     or ``DepFunTy`` binders, that every ``Level`` parameter has role
     ``Nominal``, that every ``level*#`` evidence application matches its
     signature, and that ``U u`` rules hold inside ``%L`` and ``%NC`` bindings.
   * Reject each ``SelCo`` and ``LRCo`` inside ``%L`` and ``%NC`` bindings that
     "Projection from equal types" does not permit. ``isInjectiveTyCon``
     does not have the argument kinds, so the check needs a new function.
     Use the same function for Givens in ``GHC.Tc.Solver.Equality``, for
     family equations, and for apartness in ``GHC.Core.Unify``.
5. **Erasure in ``GHC.CoreToStg`` and ``GHC.Stg.Unarise``.**

   * ``forall (u :: Level).`` compiles to an ordinary ``ForAllTy`` over a
     ``TyVar`` and disappears in ``coreToStgArgs``.
   * ``LevelLe#`` has kind ``CONSTRAINT ZeroBitRep``, so ``GHC.Stg.Unarise``
     drops ``LevelLe#`` constructor fields and ``GHC.CoreToStg`` lowers
     ``level*#`` evidence arguments to ``levelToken# :: VoidRep``.
   * Erasing the ``ULift`` wrapper requires a lowering that preserves
     its logical typing and observable behavior. Keep the data wrapper
     until this lowering is justified.
6. **Interface format (``GHC.Iface.Syntax``, ``GHC.Settings.Constants``).**
   Because ``Level``, ``U``, and ``LevelLe#`` are wired-in known-key
   ``TyCon`` definitions, ``IfaceType``, ``IfaceCoercion``, and ``IfaceExpr``
   require zero new constructors. Add an optional cached level signature
   ``ifUniverseSpec :: Maybe IfaceUniverseSpec`` to ``IfaceData`` (omitted for
   unstratified ``ModeP`` declarations so existing interfaces add zero bytes)
   under a coordinated ``hiVersion`` bump.

The implementation adds the following GHC Note to
``compiler/GHC/Builtin/WiredIn/Level.hs``::

    {- Note [Wired-in universe levels and ModeP boundary]
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    @-XStratifiedTypes@ wires @Level@, @L0@, @LUp@, @LMax@, @LevelLe#@, @U@,
    @ULift@, and zero-bit @level*#@ evidence combinators into GHC following
    Note [Wired-in sized type primitives] in GHC.Builtin.WiredIn.Size.

    The logical soundness argument requires five invariants:
      1. Canonical normal form: GHC.Core.Level normalizes Level expressions to
         max(c0, v1 + c1, ..., vk + ck) so eqType and tcUnifyTy respect ACUI
         semilattice laws.
      2. No self-typing or cycles: U u :: U (LUp u) in ModeL/ModeNC, and
         cycle detection rejects LUp u <=# u.
      3. Strong Sigma stratification: Sigma over U u inhabits at least U (LUp u),
         blocking Hook-Howe (1986).
      4. ModeP -> ModeL guard: GHC.Core.Termination checks imported ModeP
         datatypes on demand and rejects Type :: Type impredicative types from
         instantiating U u parameters.
      5. Bounded projection: in ModeL/ModeNC, an equality T a ~# T b in U u
         projects to a ~# b only if the kind of the argument is bounded at u.
         LRCo does not apply to an equality between two types in U u.
    -}

Metatheory and ``dependent-haskell-core`` Mechanization Plan
------------------------------------------------------------

Metatheoretic foundation
~~~~~~~~~~~~~~~~~~~~~~~~

The predicative hierarchy follows Martin-Löf's universe hierarchy
(Martin-Löf 1984), Harper and Pollack's algebraic universe checking
(Harper and Pollack 1991), Sozeau and Tabareau's universe polymorphism
(ITP 2014), and Carneiro's formalization of Lean's universe system with
impredicative ``Prop`` and ``ULift`` (Carneiro 2019).

Two restrictions shape the design:

* **Hook--Howe strong-``Sigma`` boundary (Hook and Howe 1986).**
  Impredicative strong ``Sigma`` over a universe
  inside the same universe reduces to ``Type :: Type`` and derives Girard's
  paradox (Girard 1972; Coquand 1986; Hurkens 1995). Placing
  ``Sigma (a :: U u) (B a)`` in ``U (LMax (LUp u) v)`` closes this loophole.
* **Separate level and mode judgments.** The library's strict-gap result
  assumes a particular duality and gap-compatibility relation. The draft
  keeps ``Level`` separate from ``ModeL``, ``ModeP``, and ``ModeNC``.

``dependent-haskell-core`` mechanization plan
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Currently, ``dependent-haskell-core`` stratifies logical types into two fixed
levels: ``Level = L0 | L1`` in ``DHCore.Dep.Logical.Universe``,
``ULevel = UL0 | UL1`` in ``DHCore.Dep.SystemDE.Syntax``, and two semantic
layers ``Red0`` / ``Red1`` in ``DHCore.Dep.Logical.NbE``, alongside Hurkens'
counterexample in ``DHCore.Dep.Logical.Girard`` under explicit encoding and
beta-law premises.

``Data.Logic.Adjoint.Level.Dependent`` in ``dependent-math`` proves
normalization and entailment for level expressions under all natural-number
valuations. Its ``ModePCode`` checker covers a finite grammar of descriptors.
These results leave the compiler's contextual Givens, FC coercions, and
source-boundary correspondence to be proved.

The mechanization upgrades this fixed two-level ``NoTypeInType`` layer to full
universe polymorphism in five steps:

1. **Level algebra module (``DHCore.Dep.Logical.Universe``).**
   Replace fixed ``L0 | L1`` with algebraic level expressions
   ``LevelExpr = L0 | LUp LevelExpr | LMax LevelExpr LevelExpr | LVar Nat``,
   natural-number valuation ``evalLevel :: LevelEnv -> LevelExpr -> Nat``,
   entailment judgment ``LevelLe``, ACUI normalization ``normLevel``, and a
   proof-producing semilattice decision procedure (mirroring
   ``DHCore.Dep.Sized.Algebra``). Prove irreflexivity of strict increase
   (``not (LevelLe (LUp u) u)``).
2. **Kernel syntax and typing (``DHCore.Dep.Syntax``, ``DHCore.Dep.Typing``,
   ``DHCore.Dep.Logical.Typing``, ``DHCore.Dep.SystemDE.Syntax``).**
   Add ``KLevel`` and ``TU LevelExpr`` (plus ``TULift``) to ``DHCore.Dep.Syntax``,
   parameterize ``LogicalKind`` and ``LogicalHasType`` by ``LevelExpr``, enforce
   ``TU u :: TU (LUp u)``, ``TAll`` at ``LMax u v``, ``KProp :: TU L0``, and
   strong ``Sigma`` at ``LMax u v`` (raising ``Sigma`` over ``TU u`` to
   ``TU (LUp u)``). Add a negative test module verifying that Hook--Howe's
   impredicative strong ``Sigma`` and Hurkens' paradox (``DHCore.Dep.Logical.Girard``)
   are unrepresentable in the stratified judgment. Restrict the projection
   coercions of the logical judgment to bounded kinds, and add the
   derivations from ``prop-types.rst`` as negative tests.
3. **Stratified semantic model (``DHCore.Dep.Logical.NbE``).**
   Generalize ``Red0`` / ``Red1`` to an indexed family of reducibility
   candidates ``RedU :: Nat -> ...`` parameterized by a finite object-level
   bound ``k`` (cumulative/indexed Grothendieck-style ``Type_u`` interpretation
   for all ``u < k`` in a metatheory that supports the required levels).
   Prove the fundamental theorem, weak-head normalization, and
   uninhabitedness of ``DVoid`` for every finite universe bound ``k`` in
   ``DHCore.Dep.Logical.Consistency``.
4. **ModeP boundary theorem (``DHCore.Dep.Logical.ModeCheck``).**
   Formalize the ``ModeP -> ModeL`` boundary checker and prove that every
   ``ModeP`` datatype admitted by the boundary guard satisfies strict
   positivity and level well-formedness at its inferred ``LevelExpr``.
5. **Kernel checker, importer, and ``.ohs`` format (``DHCore.Dep.Check``,
   ``DHCore.DepImport``, ``DHCoreHost.OHS``).**
   Extend ``DHCore.Dep.Check`` to verify ``LevelLe`` evidence and ``TU``
   formation, extend ``DHCore.DepImport`` to translate wired-in
   ``GHC.Builtin.WiredIn.Level`` primitives into ``DHCore``, and add compact
   ``.ohs`` DAG tags in ``DHCoreHost.OHS``.

Implementation Plan
-------------------

Development proceeds in four stages, each verified with ``-dcore-lint``, STG
Lint, Cmm Lint at ``-O0`` and ``-O2``, and the full GHC testsuite:

1. **Stage 1: ``Level`` algebra, ``GHC.Internal.Level``, and semilattice solver.**
   Add ``-XStratifiedTypes``, wired-in ``GHC.Builtin.WiredIn.Level``
   primitives (``Level``, ``L0``, ``LUp``, ``LMax``, ``LevelLe#``, ``U``,
   ``ULift``, and ``level*#`` evidence ``Id``s), ``Nominal`` role enforcement,
   parametric non-inspection checks, canonical ``LevelNF`` normalization in
   ``GHC.Core.Level`` / ``GHC.Core.TyCo.Compare`` / ``GHC.Core.Unify``,
   ``tryLevelSolver`` in ``GHC.Tc.Solver.Irred``, and ``ZeroBitRep`` /
   ``levelToken#`` erasure in ``GHC.CoreToStg`` and ``GHC.Stg.Unarise``.
2. **Stage 2: ``U u`` checking rules and ``ModeP -> ModeL`` boundary guard.**
   Generalize ``GHC.Core.Termination.checkLogicalTypePredicative`` to
   ``LevelExpr``, enforce ``U u :: U (LUp u)``, ``Pi`` at ``LMax u v``,
   ``Prop :: U L0``, datatype level bounds, strong ``Sigma`` stratification,
   and ``TcRnImpredicativeModePCrossing`` on ``ModeP`` imports. Restrict
   projections, family equations, and apartness to bounded kinds. Mirror
   every check in ``GHC.Core.Lint``.
3. **Stage 3: Interface caching and ``ULift`` ergonomics.**
   Add ``ifUniverseSpec`` to ``IfaceData`` under a coordinated ``hiVersion``
   bump so separate compilation caches ``ModeP -> ModeL`` eligibility and
   universe signatures without re-traversing transitive dependencies.
4. **Stage 4: End-to-end validation.**
   Verify ``Category @u @v``, ``HaskCat @u``, ``Functor``, ``Adjunction``, and
   ``Tripos`` under ``-dcore-lint`` at ``-O0`` and ``-O2``; verify negative
   tests rejecting ``U u :: U u``, ``LUp u <=# u``, Hook--Howe strong
   ``Sigma``, Hurkens' paradox, ``coerce`` level forgery, ``ModeP`` ``Dyn``
   crossing, and each projection route in ``prop-types.rst``.

Costs, Drawbacks, and Backward Compatibility
--------------------------------------------

* **Explicit ``ULift`` annotations.** Without implicit cumulativity, lifting a
  type from ``U u`` to ``U (LMax u v)`` requires writing ``ULift`` and
  ``MkULift`` / ``unULift`` (matching Lean 4). This keeps type inference
  predictable and avoids subtyping complexity in GHC's constraint solver.
* **Normalization cost in ``eqType``.** ``LevelNF`` normalization triggers
  only when comparing types of kind ``Level``; ordinary ``Type`` comparisons
  incur zero overhead.
* **Backward compatibility.** Modules that do not enable ``-XStratifiedTypes``
  are unaffected. Ordinary Haskell keeps ``Type :: Type``, and existing
  ``-XLogicalTypes`` modules checked under Variant A remain valid.

Alternatives and Unresolved Questions
-------------------------------------

Alternatives
~~~~~~~~~~~~

* **Implicit universe cumulativity ``U u <: U v`` (deferred / rejected for MVP).**
  Rocq and Agda (with ``--cumulativity``) treat ``U u`` as a subtype of ``U v``
  whenever ``u <= v``. In GHC, System FC coercions are symmetric, so implicit
  kind subtyping would require directional kind coercions throughout
  ``GHC.Tc.Utils.Unify.tcSubType``, ``GHC.Core.Unify``, and Core Lint. Explicit
  ``ULift`` avoids these changes in the MVP. Any future subsumption rule
  must relate the source and target payload types as well as their levels.
  A regression test must reject a cast from ``PUnit @L0`` to
  ``PEmpty @L0`` even with the bound ``L0 <=# L0``.
* **A higher level for datatypes with large parameters (not selected).**
  Rule 5 could also count the kinds of the parameters. All projections from
  ``U u`` would then remain. However, ``Fix``, ``Compose``, and monad
  transformers would move from ``U u`` to ``U (LUp u)``. A stack of
  transformers would move up one level for each transformer, and ``Functor``
  would need separate levels for its argument and its result. The
  restriction in ``prop-types.rst`` for equal propositions would still be
  necessary.
* **Global inferred universe constraints (deferred).**
  The draft starts with explicit local ``Level`` parameters and borrows
  graph checks for difference bounds from ``-XSizedTypes``. The relative
  inference cost and diagnostic quality require measurements.
* **Fixed ``L0``/``L1`` forever (Variant A only, rejected).**
  Fixed two-level stratification cannot express universe-polymorphic
  categories, generic universe encodings, or multi-level metatheory proofs
  inside ``%L``.

Unresolved questions
~~~~~~~~~~~~~~~~~~~~

1. **Representation-polymorphic universes ``U# :: Level -> RuntimeRep -> Type``.**
   Should ``-XStratifiedTypes`` later generalize ``U u`` to
   ``U# u r`` (with ``type U u = U# u LiftedRep``) so unlifted and unboxed
   logical types (such as ``Int#`` and ``ByteArray#``) participate directly in
   universe polymorphism?
2. **Surface syntax for ``Level`` constraints and ``U``.**
   Should ``Type`` accept an optional level argument under ``-XStratifiedTypes``
   (for example ``Type u`` as sugar for ``U u``), or should ``U u`` remain the
   distinct canonical name so ``Type`` always unambiguously means
   ``TYPE LiftedRep``?
3. **Kind-overloaded ``(<=#)`` vs. distinct ``LevelLe#``.**
   Should ``GHC.Level`` share the operator ``(<=#)`` with ``GHC.Size`` via a
   kind-restricted wired-in family over ``{Size, ExtSize, Level}``, or keep
   separate module-scoped operators ``GHC.Size.(<=#)`` and ``GHC.Level.(<=#)``?

References
----------

* Jean-Yves Girard, *Interprétation fonctionnelle et élimination des coupures
  de l'arithmétique d'ordre supérieur*, PhD thesis, Université Paris VII, 1972.
* Per Martin-Löf, *Intuitionistic Type Theory*, Bibliopolis, 1984.
* Thierry Coquand, *An Analysis of Girard's Paradox*, LICS 1986, pp. 227–236,
  1986.
* James G. Hook and Douglas J. Howe, *Impredicative Strong Existential
  Equivalent to Type:Type*, Technical Report TR 86-760, Cornell University,
  1986. `Report <https://ecommons.cornell.edu/entities/publication/387f6588-70b2-45e7-86d6-fa3248a64740>`_.
* Jesper Cockx and Dominique Devriese, *Proof-relevant unification: Dependent
  pattern matching with only the axioms of your type theory*, Journal of
  Functional Programming 28:e12, 2018.
* Robert Harper and Robert Pollack, *Type Checking with Universes*, Theoretical
  Computer Science 89(1):107–136, 1991.
* Antonius J. C. Hurkens, *A Simplification of Girard's Paradox*, TLCA 1995,
  LNCS 902, pp. 266–278, 1995.
* Matthieu Sozeau and Nicolas Tabareau, *Universe Polymorphism in Coq*, ITP
  2014, LNCS 8558, pp. 495–509, 2014.
* Andreas Abel, Andrea Vezzosi, and Théo Winterhalter, *Normalization by
  Evaluation for Sized Dependent Types*, PACMPL 1(ICFP):33, 2017.
* Mario Carneiro, *The Type Theory of Lean*, Master's thesis, Carnegie Mellon
  University, 2019.
* `Lean Language Reference: Universes <https://lean-lang.org/doc/reference/latest/The-Type-System/Universes/>`_.
* Yiyun Liu and Stephanie Weirich, *Dependently-Typed Programming with Logical
  Equality Reflection* (System DE), PACMPL 7(ICFP):202, 2023.
* GHC Proposals: `#242 (Unsaturated Type Families) <https://ghc-proposals.readthedocs.io/en/latest/proposals/0242-unsaturated-type-families.html>`_,
  `#370 (Modifiers) <https://ghc-proposals.readthedocs.io/en/latest/proposals/0370-modifiers.html>`_,
  `#378 (Dependent Type Design) <https://ghc-proposals.readthedocs.io/en/latest/proposals/0378-dependent-type-design.html>`_,
  and local drafts ``specs/logical-equality.rst``, ``specs/sized-types.rst``,
  ``specs/prop-types.rst``, and ``specs/noncomputable-types.rst``.

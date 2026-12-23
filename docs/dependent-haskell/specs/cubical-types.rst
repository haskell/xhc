Two-level cubical types for Haskell
===================================

.. highlight:: haskell
.. header:: Local proposal draft for the experimental dependent Haskell compiler.
.. sectnum::

.. note::

   **UNFINISHED**. This research proposal depends on ``-XPropTypes`` and
   ``-XStratifiedTypes``. GHC does not implement it.

   **TODO** Represent in Core the judgment that a type line is constant
   under a face assumption. Specify a rule that limits ``%NC`` ``choice``
   on fibrant types. Without it, ``%NC`` is inconsistent with univalence.

.. contents::

Introduce ``-XCubicalTypes``. This extension adds a fibrant cubical layer
``HType :: Level -> Type`` inside ``-XLogicalTypes`` and ``-XStratifiedTypes``
following Two-Level Type Theory (2LTT; Voevodsky 2013; Annenkov, Capriotti,
Kraus, and Sattler, MSCS 2023). GHC's existing ``Type``, ``U u``, ``(~#)``,
``Prop``, ``Size``, and ``Level`` remain unchanged as the outer strict (exo)
layer. The inner fibrant layer introduces an abstract De Morgan interval kind
``I :: Type``, face formulas ``Face :: Type``, path types ``PathP`` and
``Path``, partial elements ``Partial``, Kan operations ``transp`` and
``hcomp``, ``Glue`` types with computational univalence ``ua``, and Higher
Inductive Types (HITs) including the circle ``S1``, propositional truncation
``TruncP``, and computing set-quotients ``Quot``. A strict boundary wall
prevents GHC's UIP-bearing strict equalities (``(~#)`` and ``EqP``),
programmatic partiality (``%P``), and non-computable classical choice
(``%NC``) from collapsing higher paths or breaking cubical canonicity.

Motivation
----------

``-XPropTypes`` and ``-XStratifiedTypes`` propose a stratified constructive
logic with strict, proof-irrelevant equality ``EqP``. Any conversion to
nominal System FC equality ``(~#)`` must satisfy the coercion restrictions
in ``prop-types.rst``. Four capabilities motivate a separate cubical layer:

1. **Axiom-free computational function extensionality.**
   The ``-XPropTypes`` draft leaves unrestricted extensionality outside
   strict ``EqP``. In cubical type theory (Cohen, Coquand, Huber, and
   Mörtberg, TYPES 2015 / 2018), function extensionality is a one-line
   definition ``\i x -> h x i`` that computes directly when applied to an
   argument.
2. **Computational Univalence and the Structure Identity Principle (SIP).**
   Library authors often prove theorems on a convenient mathematical
   representation (for example, unary ``Nat`` or a pair-quotient integer) and
   transport those proofs and operations onto an efficient isomorphic
   representation (for example, binary ``BinNat`` or signed-magnitude ``Int``).
   With ``Glue`` types and computational univalence
   ``ua :: Equiv a b -> Path (HType u) a b``, transporting structures and
   functions across an equivalence computes directly by applying the
   equivalence functions.
3. **Computing set-quotients.**
   Everyday mathematical objects—integers as pairs of naturals, rationals,
   unordered pairs, finite multisets, and real numbers—are quotients ``A / R``
   of a carrier type by an equivalence relation. Axiomatic quotients get stuck
   during evaluation because their quotient-equality axiom has no reduction
   behavior. Cubical Higher Inductive Types implement computing set-quotients
   ``Quot a r`` whose eliminators reduce directly on ``quot x`` while enforcing
   respect for ``r`` by construction.
4. **Synthetic homotopy theory and higher structures.**
   Higher Inductive Types such as the circle ``S1``, spheres, pushouts, and
   groupoid quotients allow proving non-trivial homotopy theorems (such as
   ``pi1(S1) ~= Int``) directly inside Dependent Haskell without external
   axioms.

Why Two-Level Type Theory instead of replacing ``(~#)``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

GHC's core equality infrastructure relies on Uniqueness of Identity Proofs
(UIP):

* System FC coercions ``c :: a ~# b`` obey ``ProofIrrelProv``: any two
  coercions between the same types are definitionally equivalent.
* GADT pattern matching (``case eq of Refl -> ...``) and ``-XPropTypes``
  equality (``EqP``) enforce UIP / Axiom K automatically because all
  inhabitants of ``EqP x y :: Prop`` are definitionally equal.
* Zero-cost ``Cast`` erasure in ``GHC.CoreToStg`` depends on coercions having
  no computational content beyond unifying types.

Univalence directly contradicts UIP. The Boolean type ``BoolH`` has two
distinct self-equivalences—the identity ``idEquiv`` and negation
``notEquiv``—which produce two provably unequal paths
``reflPath /= ua notEquiv :: Path (HType L0) BoolH BoolH``.

Replacing GHC's built-in ``(~#)`` with cubical paths would break System FC
coercion erasure, GADT matching, ``-XPropTypes``, and every existing Haskell
library. Two-Level Type Theory (2LTT; Voevodsky 2013; Annenkov, Capriotti,
Kraus, and Sattler, MSCS 2023) resolves this conflict by separating two layers:

* **Outer strict (exo) layer:** GHC's existing ``Type``, ``U u``, ``(~#)``,
  ``Prop`` (with ``EqP`` and UIP), ``Size``, ``ExtSize``, and ``Level``.
  Ordinary Haskell, System DE, ``-XSizedTypes``, ``-XPropTypes``, and
  ``-XStratifiedTypes`` operate here without modification.
* **Inner fibrant (cubical) layer:** A dedicated stratified universe family
  ``HType :: Level -> Type`` (with ``HType u :: HType (LUp u)``) whose
  equality is cubical ``PathP``/``Path`` (without UIP), supporting ``transp``,
  ``hcomp``, ``Glue``, ``ua``, and HITs.

A strict one-way boundary lets fibrant types embed into the outer layer via
``Exo :: HType u -> U u``. As in 2LTT, inner types do not eliminate into outer
types. This draft adds a restriction that 2LTT does not have: strict
UIP-bearing equalities do not eliminate into ``HType u``.

Proposed Change Specification
-----------------------------

Abstract De Morgan interval ``I`` and face formulas ``Face``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Following the abstract index-kind architecture of ``Size`` (``-XSizedTypes``,
``GHC.Internal.Size``) and ``Level`` (``-XStratifiedTypes``,
``GHC.Internal.Level``), ``-XCubicalTypes`` adds two wired-in abstract index
kinds in ``GHC.Internal.Cubical``:

1. **De Morgan interval kind ``I :: Type``.**
   ``I`` is an abstract ``PrimTyCon`` (inhabiting a dedicated non-cumulative
   index sort ``IntervalUniv``, orthogonal to ``U u`` and ``HType u``) with
   five primitive constructors forming a free De Morgan algebra (Cohen,
   Coquand, Huber, and Mörtberg, TYPES 2015 / 2018)::

       data I                           -- PrimTyCon :: Type (no runtime data cons)
       type I0    :: I                  -- Left endpoint 0
       type I1    :: I                  -- Right endpoint 1
       type IMeet :: I -> I -> I        -- Minimum / conjunction (i /\ j)
       type IJoin :: I -> I -> I        -- Maximum / disjunction (i \/ j)
       type INeg  :: I -> I             -- Reversal (~ i)

   ``I`` enforces mandatory ``Nominal`` roles and parametric non-inspection:
   closed and open type families, GADTs, and ``Typeable`` cannot pattern-match
   on interval variables ``i :: I``.

   GHC's type comparator (``GHC.Core.TyCo.Compare``) and unifier
   (``GHC.Core.Unify``) normalize ``I`` expressions modulo the De Morgan
   algebra laws (bounded distributive lattice with De Morgan involution):

   .. code-block:: text

       IMeet i I0          === I0                IJoin i I0          === i
       IMeet i I1          === i                 IJoin i I1          === I1
       IMeet i i           === i                 IJoin i i           === i
       IMeet i j           === IMeet j i         IJoin i j           === IJoin j i
       INeg I0             === I1                INeg I1             === I0
       INeg (INeg i)       === i
       INeg (IMeet i j)    === IJoin (INeg i) (INeg j)
       INeg (IJoin i j)    === IMeet (INeg i) (INeg j)

   Crucially, ``I`` is a **De Morgan** algebra, not a Boolean algebra:
   ``IMeet i (INeg i)`` does **not** reduce to ``I0``, and
   ``IJoin i (INeg i)`` does **not** reduce to ``I1``.

2. **Face lattice ``Face :: Type`` and face constraints ``IsOne#``.**
   Face formulas describe boundary sub-cubes of an interval context::

       data Face                        -- PrimTyCon :: Type
       type F0   :: Face                -- Empty face (0 = 1, false)
       type F1   :: Face                -- Full face (1 = 1, true)
       type FEq0 :: I -> Face           -- Face (i = I0)
       type FEq1 :: I -> Face           -- Face (i = I1)
       type FAnd :: Face -> Face -> Face -- Conjunction of faces
       type FOr  :: Face -> Face -> Face -- Disjunction of faces

       type IsOne# :: Face -> CONSTRAINT ZeroBitRep
       type IsOne  :: Face -> Prop      -- Prop wrapper under -XPropTypes

   A local face-lattice solver in ``GHC.Core.Cubical`` (invoked from
   ``GHC.Tc.Solver.Irred`` parallel to ``trySizeSolver`` and
   ``tryLevelSolver``) normalizes face formulas to disjunctive normal form
   modulo ``FEq0 I0 === F1``, ``FEq1 I1 === F1``, ``FEq0 I1 === F0``,
   ``FEq1 I0 === F0``, ``FEq0 (INeg i) === FEq1 i``,
   ``FAnd (FEq0 i) (FEq1 i) === F0``, and De Morgan distribution over
   ``IMeet`` and ``IJoin``. A ``Given`` ``IsOne# F0`` (contradictory face)
   marks a branch absurd and discharges empty partial systems.

Fibrant universes ``HType`` and the strict 2LTT boundary wall
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``-XCubicalTypes`` adds the stratified fibrant universe family::

    type HType :: Level -> Type

Inside ``ModeL``, ``HType u`` obeys the same predicative hierarchy as ``U u``:

* ``HType u :: HType (LUp u)`` (never ``HType u :: HType u``).
* If ``A :: HType u`` and ``x :: A |- B :: HType v``, then fibrant
  ``Pi (x :: A) -> B :: HType (LMax u v)`` and fibrant
  ``Sigma (x :: A) (B x) :: HType (LMax u v)``.
* Quantifying ``forall (i :: I) -> A`` does not raise the universe level of
  ``A :: HType u`` because ``I`` lives in ``IntervalUniv``.
* Explicit fibrant lifting ``HLift :: forall (u :: Level) (v :: Level). HType u -> HType (LMax u v)``
  parallels ``ULift`` in ``-XStratifiedTypes``.

The compiler design requires six boundary checks in ``GHC.Tc.Gen.Match``,
``GHC.Core.Termination``, and ``GHC.Core.Lint``:

1. **Fibrant-to-exo inclusion (``Exo``).**
   A wired-in zero-cost inclusion embeds every fibrant type into the outer
   strict logical universe::

       type Exo :: forall (u :: Level). HType u -> U u
       exoIn  :: forall (u :: Level) (a :: HType u). a -> Exo a
       exoOut :: forall (u :: Level) (a :: HType u). Exo a -> a

   Outer strict code (and ordinary ``%P`` code via ``%L <= %P``) can consume
   values of closed 0-truncated fibrant types (such as ``NatH`` and ``IntH``)
   directly through ``Exo``.
2. **No strict exo-equality elimination into ``HType u``.**
   Pattern matching on a strict exo-level equality witness (``(~#)``,
   ``(:~:)``, or ``-XPropTypes`` ``EqP``) is **forbidden** when the target
   motive has kind ``HType u`` (proposed diagnostic
   ``TcRnStrictEqElimIntoHType``). This restriction is specific to the
   proposed FC integration. In 2LTT, outer equality eliminates into each
   type, so it implies inner equality (Annenkov et al., Lemma 2.11).

   A match on an indexed family into ``HType u`` needs the same care. If
   the unification of the indices uses UIP, the match proves UIP for paths.
   ``GHC.Tc.Gen.Match`` must accept only a match that does not need Axiom K
   (Cockx, Devriese, and Piessens 2016).

   As a boundary regression, check a function that casts ``Exo a`` to
   ``Exo b`` using outer equality, then calls ``exoOut`` at ``b``. A
   restriction on the immediate result of ``case`` alone does not check this
   use. The draft still needs a rule accounting for strict evidence through
   wrappers, GADT constraints, and Core casts. A conversion of inner paths
   to proof-irrelevant strict equality that preserves and recovers their
   transport would collapse distinct transports.
3. **No ``ModeP`` partiality in ``HType u``.**
   ``undefined``, ``error``, partial matches, unguarded general recursion,
   ``IO``, ``seq``, ``Typeable``, ``unsafeCoerce#``, and unstratified
   ``Type :: Type`` are rejected inside ``HType u``. Every ``HType u``
   datatype must satisfy strict positivity (``GHC.Core.Positivity``), and
   every recursive function on ``HType u`` must pass structural termination in
   ``GHC.Tc.Gen.Totality`` or ``-XSizedTypes`` decrease.
4. **Quarantine of ``%NC`` (``Classical.choice``).**
   Constructive fibrant ``HType u`` forbids ``%NC`` and ``choice``. The
   execution wall of ``-XNonComputableTypes`` keeps ``%NC`` terms out of
   ``%L`` code. It does not make ``choice`` safe on fibrant types.
   Unrestricted ``choice`` on ``Exo a`` contradicts univalence. Let
   ``A i = pathApp (ua notEquiv) i``, so that ``A I0`` and ``A I1`` are both
   ``BoolH``:

   .. code-block:: text

       fill i = transp (\j -> A (IMeet i j)) (FEq0 i) TrueH  :: A i
       s i    = squash (exoIn (fill i))                      :: Squash (Exo (A i))
       c i    = exoOut (choice (s i))                        :: A i

   ``s I0`` and ``s I1`` prove the same proposition ``Squash (Exo BoolH)``.
   By definitional proof irrelevance they are equal, and so are ``c I0`` and
   ``c I1``. Let ``k`` be this Boolean. Then ``pathLam (\i -> unglue (c i))``
   is a path from ``notH k`` to ``k``, which is false for each ``k``.
   ``squashNC`` moves the contradiction into ``Prop``. This is a paper
   argument. The Homotopy Type Theory book (2013, Theorem 3.2.2 and
   Exercise 3.11) has the corresponding result: no function selects an
   element of each inhabited type of a univalent universe.

   Thus ``choice`` must not apply to a type that depends on an interval
   variable. This must hold also for a type variable that a caller
   instantiates later. A restriction on ``exoOut`` alone is not sufficient,
   because an ``%L`` function that uses ``exoOut`` can receive the ``%NC``
   argument. The rule remains open.
   Preserving fibrant canonicity requires checking this separation through
   conversion, elimination, and erasure.
5. **No inner elimination into outer types.**
   ``Path``, the inductive types, and the HITs of ``HType u`` eliminate only
   into a motive in ``HType v``. This applies to ``J``, ``NatH``, ``BoolH``,
   ``S1``, ``Pushout``, ``TruncP``, and ``Quot``. It is the rule that keeps
   the two levels of 2LTT apart: with an outer motive, ``J`` would map each
   path to a strict equality (Altenkirch, Capriotti, and Kraus 2016,
   Remark 2.3). The use of closed values of ``NatH`` and ``IntH`` in outer
   code needs the separate assumption that the inner and outer types are
   isomorphic (Annenkov et al., axiom (A1) of Section 2.4).
6. **Fibrant constructor fields.**
   Each field of a constructor of ``data D ... :: HType u`` has a fibrant
   type or the type ``I``. A field of an outer type ``a :: U u`` would make a
   fibrant copy of each outer type. That operation forces UIP on the inner
   level (Annenkov et al., Theorem 2.20).

Path types (``PathP`` and ``Path``)
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Heterogeneous and homogeneous path types replace intensional identity types
inside ``HType u``::

    type PathP :: forall (u :: Level) (a :: I %U -> HType u).
                  a I0 -> a I1 -> HType u
    type Path  :: forall (u :: Level) (a :: HType u).
                  a -> a -> HType u
    type Path a x y = PathP (\_ -> a) x y

Path introduction and elimination operate over interval variables ``i :: I``:

* **Introduction:** ``pathLam :: (forall (i :: I) -> a i) -> PathP a (f I0) (f I1)``
  constructs a path from an interval-indexed family of terms.
* **Elimination:** ``pathApp :: PathP a x y -> forall (i :: I) -> a i``
  applies a path to an interval expression ``r :: I`` (written ``p @ r`` in
  examples).
* **Definitional equations (checked in ``GHC.Core.TyCo.Compare`` and
  ``GHC.Core.Lint``):**

  .. code-block:: text

      pathApp p I0            === x              (for p :: PathP a x y)
      pathApp p I1            === y              (for p :: PathP a x y)
      pathApp (pathLam f) r   === f r            (beta)
      pathLam (\i -> pathApp p i) === p          (eta)

These four rules immediately give axiom-free definitions of reflexivity
(``reflPath x = pathLam (\_ -> x)``), congruence
(``cong f p = pathLam (\i -> f (pathApp p i))``), and computational function
extensionality (``funExtH h = pathLam (\i -> \x -> pathApp (h x) i)``).

Partial elements (``Partial``) and Kan operations (``transp``, ``hcomp``)
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

To support path composition, transport, univalence, and HITs, ``-XCubicalTypes``
provides partial elements and the two primitive Kan operations of Cubical Agda
(Vezzosi, Mörtberg, and Abel, ICFP 2019):

1. **Partial elements (``Partial``) and cubical subtypes (``Sub``).**
   ``Partial :: forall (u :: Level). Face -> HType u -> Type`` is a strict
   outer-level (exo) type classifying elements defined only when a face
   formula ``phi`` equals ``F1``::

       type Partial :: forall (u :: Level). Face -> HType u -> Type
       type Sub     :: forall (u :: Level) (a :: HType u) (phi :: Face).
                       Partial phi a -> Type

   A partial element is constructed by a system of guarded clauses
   ``sys [(phi1, t1), (phi2, t2), ...]`` covering ``phi`` (so
   ``phi <=# FOr phi1 (FOr phi2 ...)``). GHC verifies that for every pair of
   clauses ``(phi_m, t_m)`` and ``(phi_n, t_n)``, ``t_m`` and ``t_n`` are
   definitionally equal under the combined face assumption
   ``IsOne# (FAnd phi_m phi_n)``. When ``phi === F0``, the empty system
   ``emptySys :: Partial F0 a`` is trivially well-typed.

2. **Generalized transport (``transp``).**
   Given ``a :: I %U -> HType u`` and ``x :: a I0``, the primitive
   ``transp a phi x`` has type ``a I1`` when the type line is judgmentally
   constant under the face. The schematic premise is::

       G, i : I, phi |- a i === a I0 : HType u

   This is the rule of Huber (2017, Section 2.1). The checker must
   establish the premise by conversion in the context with ``i`` and
   ``phi``. An equivalence between the endpoints is not sufficient. Core
   Lint must repeat the check. Two cases show the effect of the rule:

   * At ``phi = F0``, the face assumption is contradictory, so each line
     satisfies the premise. This is ordinary transport.
   * At ``phi = F1``, the face adds no assumption. So ``a i`` must convert to
     ``a I0`` for a variable ``i``. Let ``a i = pathApp (ua e) i``. This is a
     ``Glue`` type on the face ``FOr (FEq0 i) (FEq1 i)``. For a variable
     ``i`` this face is not ``F1``, so the type does not reduce to an
     endpoint, and the checker rejects the term. The result is the same for
     ``notEquiv``, where both endpoints are ``BoolH``.

   Encoding the judgment in GHC Core remains open.

   * **Face reduction:** ``transp a F1 x === x`` after the constancy check.
   * **``Pi`` types:** transports a function ``f :: a I0 -> b I0`` by
     pre-composing reverse transport along ``a`` and post-composing forward
     transport along ``b``.
   * **``Sigma`` types:** transports the first component along ``a`` and the
     second component along ``b`` indexed by the intermediate transport path.
   * **``PathP`` types:** transports path endpoints and applies ``hcomp`` to
     adjust boundaries.
   * **Inductive types (``BoolH``, ``NatH``):** ``transp (\_ -> NatH) phi n``
     reduces structurally on constructors (``ZeroH -> ZeroH``,
     ``SuccH k -> SuccH (transp ... k)``).

3. **Homogeneous composition (``hcomp``).**
   Given a fibrant type ``a :: HType u``, a face ``phi :: Face``, an open-box
   wall ``u :: forall (i :: I) -> Partial phi a``, and a base ``u0 :: a`` that
   agrees with ``u I0`` on ``phi``::

       hcomp :: forall (u :: Level) (a :: HType u) (phi :: Face).
                (forall (i :: I) -> Partial phi a)
             -> Sub a phi (u I0)
             -> a

   Key cubical computation rules:

   * **Face reduction:** ``hcomp a F1 u _ === u I1`` definitionally.
   * **``Pi`` types:** pushes ``hcomp`` pointwise under the lambda binder.
   * **``Sigma`` types:** applies ``hcomp`` to the first component and
     heterogeneous composition (``comp``) to the second component.
   * **``PathP`` types:** composes the tube and base pointwise along the path
     dimension, extending the face with ``FEq0 j \/ FEq1 j``.
   * **Discrete inductive types (``BoolH``, ``NatH``):** reduces directly when
     the base constructor is exposed, preserving canonicity.

``Glue`` types, Computational Univalence (``ua``), and SIP
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Equivalences in ``HType u`` are functions with contractible fibers::

    type Fiber :: forall (u :: Level) (v :: Level) (a :: HType u) (b :: HType v).
                  (a -> b) -> b -> HType (LMax u v)
    type Fiber f y = Sigma a (\x -> Path b (f x) y)

    type IsEquiv :: forall (u :: Level) (v :: Level) (a :: HType u) (b :: HType v).
                    (a -> b) -> HType (LMax u v)
    type IsEquiv f = forall (y :: b). IsContr (Fiber f y)

    type Equiv :: forall (u :: Level) (v :: Level).
                  HType u -> HType v -> HType (LMax u v)
    type Equiv a b = Sigma (a -> b) IsEquiv

``Glue`` types attach partial equivalences along a face ``phi`` to a base
fibrant type ``a``::

    type Glue :: forall (u :: Level) (phi :: Face) (a :: HType u).
                 Partial phi (Sigma (HType u) (\t -> Equiv t a)) -> HType u

To introduce ``glue t a0``, restrict ``ts`` to the face context
``G, phi``. Its projections give a type ``T`` and an equivalence
``e :: Equiv T a`` in that context. The section ``t`` has type ``T``
in ``G, phi``. The base ``a0 :: a`` is defined in ``G`` and must
agree with ``e t`` in ``G, phi``. Here ``e t`` applies the forward
function of ``e``. These premises give ``glue t a0 :: Glue phi a ts``
in ``G``.

In ``G, phi``, ``Glue phi a ts`` is definitionally equal to ``T``,
and ``glue t a0`` is definitionally equal to ``t``. Given
``z :: Glue phi a ts`` in ``G``, ``unglue z :: a`` in ``G``.
Under the face assumption, ``unglue z === e z``. The global computation
rule is ``unglue (glue t a0) === a0``. These judgments follow Figure 4
and Section 7.2 of the `CCHM paper`_.

For a full face and ``ts`` supplying ``(BoolH, notEquiv)``,
``TrueH`` has type ``Glue F1 BoolH ts`` by conversion. Applying
``unglue`` to this point must compute to ``FalseH``. This uses the
face rule on ``TrueH`` without requiring an explicit ``glue`` term.

**Computational Univalence (``ua``).** Using ``Glue`` over the boundary face
``FOr (FEq0 i) (FEq1 i)``, univalence is a **defined combinator**, not an
axiom::

    ua :: forall (u :: Level) (a :: HType u) (b :: HType u).
          Equiv a b -> Path (HType u) a b
    ua e = pathLam (\i ->
      Glue (FOr (FEq0 i) (FEq1 i)) b
        (sys [ (FEq0 i, (a, e))
             , (FEq1 i, (b, idEquiv b)) ]))

The ``Glue`` transport rule reduces ``transport (ua e) x`` to transport
in the constant family ``b`` applied to ``fst e x``. In Cubical Agda
the general computation rule ``uaβ`` is a path to ``fst e x``. Specific
closed types and values can compute further by their own rules.

**Structure Identity Principle (SIP).** For ``S :: HType u -> HType v``,
a path between the structured types ``(a, sa)`` and ``(b, sb)`` over
``ua e`` requires a dependent path between ``sa`` and ``sb`` in
``\i -> S (pathApp (ua e) i)``. A SIP theorem for a particular structure
must convert its chosen preservation evidence into this dependent path.
For example, the identity equivalence on ``BoolH`` fails to preserve the
point between the structures pointed at ``TrueH`` and ``FalseH``. A
structured path then permits transport of laws that mention the structure.

Higher Inductive Types (HITs), h-levels, and set-quotients
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``-XCubicalTypes`` permits fibrant datatype declarations ``hdata`` (or
``data D ... :: HType u``) to include both point constructors and **path
constructors** targeting ``PathP``/``Path`` over ``D``:

1. **Circle (``S1``):** ::

       hdata S1 :: HType L0 where
         Base :: S1
         Loop :: Path S1 Base Base

2. **Pushouts:** ::

       hdata Pushout (a :: HType u) (b :: HType v) (c :: HType w)
                     (f :: c -> a) (g :: c -> b) :: HType (LMax u (LMax v w)) where
         InlPO  :: a -> Pushout a b c f g
         InrPO  :: b -> Pushout a b c f g
         PushPO :: forall (x :: c). Path (Pushout a b c f g) (InlPO (f x)) (InrPO (g x))

3. **Propositional truncation (``TruncP``):** ::

       hdata TruncP (a :: HType u) :: HType u where
         IncTrunc    :: a -> TruncP a
         SquashTrunc :: forall (x :: TruncP a) (y :: TruncP a).
                        Path (TruncP a) x y

   Unlike ``-XPropTypes``'s strict outer-layer ``Squash :: TYPE r -> Prop``,
   ``TruncP`` lives inside ``HType u`` and eliminates into any fibrant
   ``IsProp`` type, in which any two elements are connected by a path.
   The condition that any two parallel paths are connected is ``IsSet``.
   For example, ``BoolH`` is a set but fails the target condition for
   truncation elimination.

4. **Homotopy level (h-level) predicates:** ::

       type IsContr (a :: HType u) = Sigma a (\x -> forall (y :: a). Path a x y)
       type IsProp  (a :: HType u) = forall (x :: a) (y :: a). Path a x y
       type IsSet   (a :: HType u) = forall (x :: a) (y :: a)
                                            (p :: Path a x y) (q :: Path a x y).
                                     Path (Path a x y) p q

5. **Computing set-quotients (``Quot``):** ::

       hdata Quot (a :: HType u) (r :: a -> a -> HType v) :: HType (LMax u v) where
         MkQuot    :: a -> Quot a r
         EqQuot    :: forall (x :: a) (y :: a). r x y -> Path (Quot a r) (MkQuot x) (MkQuot y)
         TruncQuot :: forall (x :: Quot a r) (y :: Quot a r)
                             (p :: Path (Quot a r) x y) (q :: Path (Quot a r) x y).
                      Path (Path (Quot a r) x y) p q

   Pattern matching a HIT checks two obligations in ``GHC.Tc.Gen.Match``:

   * Every point and path constructor has a clause, and each path-constructor
     clause's endpoints match the corresponding point-constructor clauses
     definitionally at ``I0`` and ``I1``.
   * The planned eliminators preserve formal ``hcomp``. Cubical Agda
     provides a precedent. The supported declarations and their checked
     elaboration rules remain to be specified.

Interaction with ``-XPropTypes``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``-XCubicalTypes`` composes with ``-XPropTypes`` rather than duplicating a
strict-proposition layer:

* Face evidence ``IsOne phi :: Prop`` is proof-irrelevant and erased.
  Checking ``transp`` constancy and partial-system overlaps requires
  conversion under face assumptions.
* ``Prop`` stays strictly in the outer exo layer (``Prop :: U L0``): a
  ``Prop`` type is not a fibrant ``HType u``, though any fibrant ``a :: HType u``
  can be strictly truncated into ``Prop`` via ``Squash (Exo a) :: Prop``.
* Conversely, ``EqP`` in ``Prop`` obeys UIP and cannot eliminate into
  ``HType u``. This is the added restriction of boundary check 2.

Proposed Library Change Specification
-------------------------------------

Expose ``Data.Cubical`` (backed by wired-in ``GHC.Internal.Cubical``)::

    module Data.Cubical
      ( -- * De Morgan interval and face formulas
        I
      , I0
      , I1
      , IMeet
      , IJoin
      , INeg
      , Face
      , F0
      , F1
      , FEq0
      , FEq1
      , FAnd
      , FOr
      , IsOne#
      , IsOne

        -- * Fibrant universes and 2LTT embedding
      , HType
      , HLift (..)
      , Exo
      , exoIn
      , exoOut

        -- * Paths, partial elements, and Kan operations
      , PathP
      , Path
      , pathLam
      , pathApp
      , reflPath
      , symPath
      , transPath
      , congPath
      , funExtH
      , J
      , Partial
      , Sub
      , inS
      , outS
      , transp
      , transport
      , hcomp

        -- * Equivalences, Glue, and Univalence
      , Fiber
      , IsContr
      , IsProp
      , IsSet
      , IsEquiv
      , Equiv
      , idEquiv
      , Glue
      , glue
      , unglue
      , ua

        -- * Core Higher Inductive Types
      , S1 (..)
      , Pushout (..)
      , TruncP (..)
      , Quot (..)
      , elimQuot
      ) where

Examples
--------

Example 1: Axiom-free ``funExtH`` and a computation goal for ``ua notEquiv``::

    {-# LANGUAGE CubicalTypes, DependentTypes, LogicalTypes,
                 PropTypes, StratifiedTypes #-}

    import Data.Cubical
    import GHC.Level

    -- | Function extensionality computes with zero axioms.
    funExtH :: forall (u :: Level) (v :: Level)
                      (a :: HType u) (b :: a -> HType v)
                      (f :: foreach (x :: a) -> b x)
                      (g :: foreach (x :: a) -> b x).
               (forall (x :: a) -> Path (b x) (f x) (g x))
            -> Path (foreach (x :: a) -> b x) f g
    funExtH h = pathLam (\i -> \x -> pathApp (h x) i)

    -- | Boolean negation equivalence and computational univalence.
    notH :: BoolH -> BoolH
    notH TrueH  = FalseH
    notH FalseH = TrueH

    notEquiv :: Equiv BoolH BoolH
    notEquiv = (notH, notIsEquiv)

    notPath :: Path (HType L0) BoolH BoolH
    notPath = ua notEquiv

    -- Regression goal. Use the ua computation path, specialized to notEquiv.
    negatedTrue :: Path BoolH (transport notPath TrueH) FalseH

Example 2: Circle ``S1`` and the winding number (``pi1(S1) ~= IntH`` sketch)::

    {-# LANGUAGE CubicalTypes, DependentTypes, LogicalTypes,
                 PropTypes, StratifiedTypes #-}

    import Data.Cubical
    import GHC.Level

    -- | Integer successor equivalence used to build the universal cover of S1.
    succEquiv :: Equiv IntH IntH
    succEquiv = (succIntH, succIntHIsEquiv)

    -- | Universal cover (helix) over S1: Base maps to IntH, Loop maps to ua succEquiv.
    helix :: S1 -> HType L0
    helix Base       = IntH
    helix (Loop @ i) = pathApp (ua succEquiv) i

    -- | Winding number of any loop based at Base.
    winding :: Path S1 Base Base -> IntH
    winding p = transport (pathLam (\i -> helix (pathApp p i))) zeroIntH

    -- Regression goal. Use the ua computation path for succEquiv.
    windingLoop :: Path IntH (winding (pathLam (\i -> Loop @ i))) oneIntH

Example 3: Computing set-quotients (``IntQ``) and SIP transport::

    {-# LANGUAGE CubicalTypes, DependentTypes, LogicalTypes,
                 PropTypes, StratifiedTypes #-}

    import Data.Cubical
    import GHC.Level

    -- | Equivalence relation (a, b) ~ (c, d) iff a + d = c + b on pairs of NatH.
    type DiffRel :: (NatH, NatH) -> (NatH, NatH) -> HType L0
    type DiffRel p q = Path NatH (addNatH (fst p) (snd q)) (addNatH (fst q) (snd p))

    -- | Integers defined directly as a computing set-quotient (NatH x NatH) / DiffRel.
    type IntQ :: HType L0
    type IntQ = Quot (NatH, NatH) DiffRel

    -- | Addition on IntQ respects DiffRel and computes directly on MkQuot representatives.
    addIntQ :: IntQ -> IntQ -> IntQ
    addIntQ = elimQuot2 isSetQuot
      (\(a, b) (c, d) -> MkQuot (addNatH a c, addNatH b d))
      addIntQRespectsL
      addIntQRespectsR

    -- | Carrier path for the transport of addition, assuming intEquiv.
    intPath :: Path (HType L0) IntQ IntH
    intPath = ua intEquiv

    -- | Transport addition along intPath.
    addTransported :: IntH -> IntH -> IntH
    addTransported = transport (pathLam (\i -> let t = pathApp intPath i in t -> t -> t)) addIntQ

The agreement between ``addTransported`` and the existing addition on ``IntH``
requires an addition-preservation proof. Transport along the carrier path
alone gives the transported operation.

Effect and Interactions
-----------------------

* **Proof-irrelevant propositions (``-XPropTypes``).** ``Prop`` hosts face
  validity ``IsOne``. Constancy and overlap checks use face-restricted
  conversion. The proposed boundary restricts ``EqP`` elimination into
  ``HType u``.
* **Stratified universes (``-XStratifiedTypes``).** ``HType u`` reuses the
  exact ``Level`` algebra (``L0``, ``LUp``, ``LMax``, ``LevelLe#``) and
  semilattice solver of ``-XStratifiedTypes`` so ``HType u :: HType (LUp u)``
  avoids Girard's and Hurkens' paradoxes.
* **Logical modality (``-XLogicalTypes``, ``-XLogical``).** ``HType u`` lives
  inside the total logical fragment (``%L``) and embeds into ``U u`` via
  ``Exo``, so ordinary ``%L`` and ``%P`` code can consume closed 0-truncated
  results (such as ``winding Loop :: IntH``) without enabling
  ``-XCubicalTypes``.
* **Non-computable classical mode (``-XNonComputableTypes``).**
  Unrestricted ``choice`` on ``HType u`` types is inconsistent with
  univalence (boundary check 4). ``%NC`` definitions over fibrant types need
  the restricted rule. The execution wall must preserve constructive
  observations, including through the ``Exo`` interface.
* **Sized types (``-XSizedTypes``).** ``Size`` and ``ExtSize`` remain
  orthogonal to ``I`` and ``HType u``. Sized recursion can certify termination
  of recursive functions over ``HType u`` inductive types and HITs.
* **Linear types (``-XLinearTypes``).** Multiplicity annotations remain
  orthogonal; interval binders ``(i :: I)`` are structural (allowing
  duplication and weakening in De Morgan diagonals ``IMeet i i`` and constant
  paths).
* **``seq``, ``Typeable``, and ``Coercible``.** All three operate on outer
  ``TYPE r`` types and cannot inspect ``I``, ``Face``, or ``HType u``
  directly. ``I`` and ``Face`` parameters enforce mandatory ``Nominal`` roles.

Core, System FC, Runtime, and Codegen Design
--------------------------------------------

Size and universe level evidence can erase before STG. Cubical operations
require computational primitives and face-restricted conversion.

What reuses existing GHC infrastructure
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

1. **Index kinds and local constraint solving (``GHC.Builtin.WiredIn.Cubical``,
   ``GHC.Core.Cubical``, ``GHC.Tc.Solver.Irred``).**
   ``I``, ``Face``, ``IsOne#``, and ``HType`` wire in using the same pattern as
   ``GHC.Builtin.WiredIn.Size`` and ``GHC.Builtin.WiredIn.Level``.
   ``tryFaceSolver`` integrates into ``GHC.Tc.Solver.Irred`` beside
   ``trySizeSolver`` and ``tryLevelSolver`` to normalize De Morgan face
   formulas and detect ``IsOne# F0`` contradictions.
2. **Universe stratification and totality.**
   ``HType u`` reuses ``GHC.Core.Level``, ``GHC.Core.Positivity``,
   ``GHC.Core.Termination``, and ``GHC.Tc.Gen.Totality``.

What ``-XCubicalTypes`` adds to Core, Conversion, and Runtime
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

1. **Face-restricted cubical conversion (``GHC.Core.TyCo.Compare``,
   ``GHC.Core.Unify``).**
   Checking ``Partial`` overlap agreements and HIT path endpoints requires
   comparing expressions *modulo a local face context* ``IsOne# phi`` (which
   substitutes ``i |-> I0`` or ``i |-> I1`` along each conjunctive face
   branch), plus De Morgan normalization and definitional reduction of
   ``pathApp``, ``transp``, ``hcomp``, ``Glue``, and ``unglue``. This is a
   substantial extension to GHC's type-level reducer and unifier.
2. **Computational Core primitives (``GHC.Core`` and ``GHC.Core.Lint``).**
   ``pathLam#``, ``pathApp#``, ``sys#`` (partial systems), ``transp#``,
   ``hcomp#``, ``glue#``, ``unglue#``, and HIT formal ``hcomp`` constructors
   must be represented as computational Core primitives (or dedicated
   ``Expr`` forms) with custom type-and-boundary checking in
   ``GHC.Core.Lint``. Unlike ``coerceSize#``, ``transp#`` and ``hcomp#``
   must preserve computation. On ``transport (ua notEquiv) TrueH``, a
   lowering to the identity gives ``TrueH`` instead of ``FalseH``.
3. **Runtime lowering and erasure strategy (``GHC.CoreToStg``,
   ``GHC.Stg.Unarise``).**

   * **Zero-bit erasure of faces and intervals on 0-truncated outputs.**
     ``IsOne# phi`` has kind ``CONSTRAINT ZeroBitRep`` and erases to a
     zero-width ``cubicalToken# :: VoidRep``. When a closed 0-truncated
     (``IsSet``) computation (such as ``winding Loop :: IntH`` or
     ``addIntQ (MkQuot (3, 1)) (MkQuot (2, 0))``) evaluates or specializes at
     compile time, all intermediate interval variables, faces, ``Glue``
     wrappers, and path terms disappear completely from the resulting ``IntH``
     or ``NatH`` STG value.
   * **Runtime Kan evaluation for open / unspecialized fibrant terms.**
     Unnormalized fibrant terms that invoke ``transp#``, ``hcomp#``, or
     ``Glue`` at runtime require runtime representation of interval tags,
     partial-system closures, and HIT ``hcomp`` constructors—mirroring the
     known engineering complexity and runtime overhead of Cubical Agda when
     deep ``hcomp`` stacks accumulate.
   * **Zero overhead outside ``-XCubicalTypes``.** Because 2LTT isolates
     ``HType u`` from ``Type`` and ``U u``, modules that do not enable
     ``-XCubicalTypes`` incur zero compile-time conversion overhead and zero
     runtime STG changes.
4. **Interface serialization (``GHC.Iface.Syntax``, ``GHC.Settings.Constants``).**
   Extend ``IfaceData`` with ``ifIsFibrant :: !Bool`` and HIT path-constructor
   boundary signatures, plus wired-in cubical primitives in ``IfaceExpr`` under
   a coordinated ``hiVersion`` bump.

The implementation adds the following GHC Note to
``compiler/GHC/Core/Lint.hs``::

    {- Note [Two-level cubical layer and 2LTT boundary wall]
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    -XCubicalTypes adds a fibrant cubical layer HType :: Level -> Type inside
    GHC's outer strict (exo) layer (Type, U u, ~#, Prop, Size, Level).

    A soundness argument for the proposed compiler needs these invariants:
      1. De Morgan interval and face algebra: I and Face are abstract index
         kinds with mandatory Nominal roles, parametric non-inspection, and
         De Morgan normalization in GHC.Core.Cubical.
      2. Strict boundary wall: GHC.Tc.Gen.Match and GHC.Core.Lint reject
         direct elimination of strict exo-equalities into HType u, and
         elimination of inner types into outer motives. Constructor fields
         of HType u datatypes are fibrant.
         The boundary proof must cover indirect uses through Exo and casts.
      3. Totality and %NC quarantine: ModeP partiality cannot enter HType u,
         and %NC classical choice does not apply to a type that depends on
         an interval variable.
      4. Boundary checking: Core Lint verifies Partial overlap coherence,
         transp constancy by face-restricted conversion, Glue equivalence fibers,
         and HIT path-constructor endpoint agreement.
    -}

Metatheory and ``dependent-haskell-core`` Mechanization Plan
------------------------------------------------------------

Cubical and 2LTT metatheory
~~~~~~~~~~~~~~~~~~~~~~~~~~~

Three results motivate separate proof obligations for this design:

1. **De Morgan cubical sets and Kan fibrations (Cohen, Coquand, Huber, and
   Mörtberg, TYPES 2015 / 2018; Vezzosi, Mörtberg, and Abel, ICFP 2019).**
   Cohen et al. interpret their composition and ``Glue`` rules in
   De Morgan cubical sets, giving a constructive account of univalence.
   Cubical Agda uses a variant with ``transp`` and ``hcomp``. The
   proposed ``HType u`` and its FC integration still need an interpretation.
   This model does not justify results about spaces. Cavallo and Sattler
   (LICS 2026) report that it has a "pathological" homotopy theory. They
   know no model in spaces for a strict theory with both reversal and
   connections, which is the interval of this draft.
2. **Canonicity for cubical type theory (Huber, JAR 2019).**
   Corollary 1 proves judgmental equality of a natural number to a unique
   numeral in a context containing only interval variables. Section 5
   treats the circle and propositional truncation as particular extensions.
   Canonicity for this draft's ``NatH`` and ``BoolH`` with its proposed HITs
   remains a goal, as does agreement with execution after erasure.
3. **Two-Level Type Theory soundness (Annenkov, Capriotti, Kraus, and
   Sattler, MSCS 2023).**
   Annenkov et al. give models with distinct outer and inner equalities
   and prove conservativity for specified 2LTT systems. Their result leaves
   this draft's FC casts, ``Exo``, erasure, and programmatic boundary to be
   justified together.

``dependent-haskell-core`` mechanization plan
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The planned ``DHCore.Dep.Cubical.*`` modules would build on the proposed
stratified logical layer. They must show that cubical conversion and
elimination remain sound in the presence of the outer rules:

1. **De Morgan cube category (``DHCore.Dep.Cubical.Cube``).**
   Formalize the De Morgan cube category ``Cube`` (contexts of interval
   variables, De Morgan substitutions, face maps, degeneracies, connections,
   and reversals) and the face-formula lattice ``Face`` with a verified
   disjunctive-normal-form decision procedure inside ``dependent-haskell-core``.
2. **Two-level cubical syntax (``DHCore.Dep.Cubical.Syntax``).**
   Define the two-level syntax separating strict exo types (``U u``, ``Prop``,
   ``Partial``) from fibrant types (``HType u``, ``PathP``, ``Glue``, HITs),
   together with ``Exo``, ``pathLam``, ``pathApp``, ``sys``, ``transp``, and
   ``hcomp``. Prove interval and term substitution commutation laws.
3. **Typing and 2LTT boundary wall (``DHCore.Dep.Cubical.Typing``).**
   Formalize the exo and fibrant typing judgments and prove the boundary
   property for outer evidence, including indirect uses. Prove that
   transport distinguishes ``ua notEquiv`` from ``reflPath``.
4. **Cubical reduction and conversion (``DHCore.Dep.Cubical.Reduce``).**
   Formalize face-restricted conversion and the computational rules for
   ``pathApp``, ``transp``, ``hcomp``, ``Glue``, and HIT eliminators (``S1``,
   ``TruncP``, ``Quot``), proving type preservation and face stability.
5. **Presheaf / Kan semantics and canonicity
   (``DHCore.Dep.Cubical.Presheaf``, ``DHCore.Dep.Cubical.Canonicity``).**
   Build the presheaf model over ``Cube`` in ``dependent-haskell-core``
   validating Kan operations, ``Glue`` univalence, and 2LTT exo/fibrant
   soundness, followed by a computability proof (Huber 2019)
   establishing closed ``NatH`` and ``BoolH`` canonicity in constructive
   ``HType L0``.

Implementation Plan
-------------------

``-XCubicalTypes`` is a multi-stage future research project dependent on
completed ``-XPropTypes`` and ``-XStratifiedTypes`` implementations:

1. **Stage 1: Interval ``I``, ``Face`` solver, and ``PathP`` (no Kan ops).**
   Add ``-XCubicalTypes``, wired-in ``I``, ``Face``, ``IsOne#``, ``HType``,
   ``Exo``, and ``PathP``/``Path`` with De Morgan normalization in
   ``GHC.Core.Cubical``, ``tryFaceSolver`` in ``GHC.Tc.Solver.Irred``, the
   2LTT strict-equality wall in ``GHC.Tc.Gen.Match`` and ``GHC.Core.Lint``,
   and axiom-free ``funExtH``.
2. **Stage 2: ``Partial``, ``Sub``, ``transp``, and ``hcomp``.**
   Implement face-restricted conversion in ``GHC.Core.TyCo.Compare``,
   partial-system overlap checking, and computational ``transp#`` / ``hcomp#``
   for ``Pi``, ``Sigma``, ``PathP``, and discrete inductive types (``BoolH``,
   ``NatH``, ``IntH``).
3. **Stage 3: ``Glue`` types and computational univalence ``ua``.**
   Implement ``Glue``, ``glue#``, ``unglue#``, ``Equiv``, and ``ua``, verifying
   that ``transport (ua notEquiv) TrueH`` reduces to ``FalseH`` under
   ``-dcore-lint``.
4. **Stage 4: Higher Inductive Types, computing quotients, and erasure.**
   Add ``hdata`` path-constructor checking, automatic ``hcomp`` constructors,
   ``S1``, ``Pushout``, ``TruncP``, and ``Quot``. Verify ``winding Loop``,
   ``addIntQ``, and SIP transport with ``-dcore-lint`` and 0-truncated STG
   erasure checks.

Costs, Drawbacks, and Backward Compatibility
--------------------------------------------

* **High compiler complexity.** Unlike ``-XSizedTypes`` and
  ``-XStratifiedTypes``, cubical type checking requires face-restricted
  conversion, ``Partial`` overlap verification, and computational ``transp`` /
  ``hcomp`` / ``Glue`` reduction rules inside GHC Core.
* **Runtime cost of unnormalized Kan stacks.** Unspecialized ``hcomp`` and
  ``Glue`` terms incur substantial runtime overhead (a known challenge in
  Cubical Agda). Optimizing or specializing 0-truncated outputs before STG is
  an active research problem.
* **Backward compatibility.** Modules that do not enable ``-XCubicalTypes``
  are unaffected. GHC's outer layer (``Type``, ``U u``, ``(~#)``, ``Prop``,
  ``Size``, ``Level``) keeps unchanged semantics, conversion, and codegen.

Alternatives and Unresolved Questions
-------------------------------------

Alternatives
~~~~~~~~~~~~

* **Observational Type Theory (``TT_obs``; Pujet and Tabareau, POPL 2022).**
  For users who want computational ``funext`` and computing set-quotients
  *with* UIP (and without univalence or higher homotopy types), Observational
  Type Theory extends ``Prop`` / ``SProp`` with type-directed definitional
  equality and cast rules at significantly lower implementation complexity
  than full cubical type theory. ``-XPropTypes`` supports adding
  observational equality as a lighter-weight intermediate milestone before
  ``-XCubicalTypes``.
* **Cartesian cubical type theory (Angiuli et al., MSCS 2021).**
  Uses a Cartesian cube category without De Morgan connections (``IMeet`` /
  ``IJoin``) or reversal (``INeg``), trading simpler interval syntax for
  explicit diagonal cofibrations ``i = j`` and diagonal composition rules.
  De Morgan cubes (CCHM / Cubical Agda) simplify path contraction, ``J``, and
  ``hcomp`` ergonomics and match the largest existing cubical library
  ecosystem.
* **Replacing GHC's ``(~#)`` directly with cubical paths (rejected).**
  Breaks UIP, System FC ``ProofIrrelProv``, GADT matching, zero-cost coercion
  erasure, and ``-XPropTypes``. Two-Level Type Theory avoids every one of
  those regressions.

Unresolved questions
~~~~~~~~~~~~~~~~~~~~

1. **Compilation strategy for runtime ``transp#`` and ``hcomp#``.** Should
   GHC evaluate cubical Kan operations primarily via compile-time
   normalization/specialization before STG (for 0-truncated outputs), or
   maintain a full runtime STG representation of interval tags and partial
   systems?
2. **Surface syntax for partial systems and interval binders.** Should
   ``-XCubicalTypes`` introduce dedicated surface syntax for ``Partial``
   systems (such as ``[ (i = I0) -> t0 | (i = I1) -> t1 ]``) and interval
   pattern matching on HIT path constructors, or keep combinator syntax in the
   first prototype?
3. **Interoperability between ``Nat`` / ``Int`` and ``NatH`` / ``IntH``.**
   Should GHC treat strictly positive, discrete, 0-truncated ``U L0``
   datatypes (such as ``Bool`` and ``Nat``) as automatically fibrant
   (matching 2LTT's strict-isomorphism axiom for natural numbers in Annenkov,
   Capriotti, Kraus, and Sattler, MSCS 2023), or keep ``Nat`` and ``NatH``
   distinct with explicit conversion functions?
4. **Coinductive HITs and ``-XSizedTypes``.** How should ``hcomp`` interact
   with ``Delayed`` and ``{-# COINDUCTIVE #-}`` types inside ``HType u``?

References
----------

* Vladimir Voevodsky, *A Simple Type System with Two Identity Types* (Homotopy
  Type System, HTS), unpublished note, 2013.
* Cyril Cohen, Thierry Coquand, Simon Huber, and Anders Mörtberg, *Cubical
  Type Theory: A Constructive Interpretation of the Univalence Axiom*, TYPES
  2015, LIPIcs 69, pp. 5:1–5:34, 2018.
  `CCHM paper <https://drops.dagstuhl.de/entities/document/10.4230/LIPIcs.TYPES.2015.5>`_.
* Simon Huber, *Canonicity for Cubical Type Theory*, Journal of Automated
  Reasoning 63(2):173–210, 2019.
  `Canonicity paper <https://link.springer.com/article/10.1007/s10817-018-9469-1>`_.
* Andrea Vezzosi, Anders Mörtberg, and Andreas Abel, *Cubical Agda: A
  Dependently Typed Programming Language with Univalence and Higher Inductive
  Types*, PACMPL 3(ICFP):87, pp. 1–29, 2019; journal version JFP 31:e8, 2021.
  `Journal version <https://doi.org/10.1017/S0956796821000034>`_ and
  `transport rules <https://agda.readthedocs.io/en/stable/language/cubical.html#transport>`_.
* `Cubical Agda SIP library <https://github.com/agda/cubical/blob/master/Cubical/Foundations/SIP.agda>`_,
  definition ``UnivalentStr``.
* Gaëtan Gilbert, Jesper Cockx, Matthieu Sozeau, and Nicolas Tabareau,
  *Definitional Proof-Irrelevance without K*, PACMPL 3(POPL):3, pp. 1–28,
  2019.
* Carlo Angiuli, Guillaume Brunerie, Thierry Coquand, Robert Harper, Kuen-Bang
  Hou (Favonia), and Daniel R. Licata, *Syntax and Models of Cartesian Cubical
  Type Theory*, Mathematical Structures in Computer Science 31(4):424–468,
  2021.
* Loïc Pujet and Nicolas Tabareau, *Observational Equality: Now for Good*,
  PACMPL 6(POPL):32, 2022.
* Danil Annenkov, Paolo Capriotti, Nicolai Kraus, and Christian Sattler,
  *Two-Level Type Theory and Applications*, Mathematical Structures in
  Computer Science 33(8):688–743, 2023.
  `2LTT paper <https://doi.org/10.1017/S0960129523000130>`_, Sections 2.4–2.6.
* Thorsten Altenkirch, Paolo Capriotti, and Nicolai Kraus, *Extending Homotopy
  Type Theory with Strict Equality*, CSL 2016, LIPIcs 62, 2016.
* Simon Huber, *A Cubical Type Theory for Higher Inductive Types*, note, 2017,
  revised 2022. `Note <https://simhu.github.io/misc/hcomp.pdf>`_.
* Jesper Cockx, Dominique Devriese, and Frank Piessens, *Eliminating Dependent
  Pattern Matching without K*, Journal of Functional Programming 26, 2016.
  `DOI <https://doi.org/10.1017/S0956796816000174>`__.
* Evan Cavallo and Christian Sattler, *Eliminating Reversals from Cubical Type
  Theories*, LICS 2026, LIPIcs, article 27, 2026.
  `DOI <https://doi.org/10.4230/LIPIcs.LICS.2026.27>`__.
* The Univalent Foundations Program, *Homotopy Type Theory: Univalent
  Foundations of Mathematics*, Institute for Advanced Study, 2013.
* GHC Proposals: `#106 (Type Data) <https://ghc-proposals.readthedocs.io/en/latest/proposals/0106-type-data.html>`_,
  `#242 (Unsaturated Type Families) <https://ghc-proposals.readthedocs.io/en/latest/proposals/0242-unsaturated-type-families.html>`_,
  `#370 (Modifiers) <https://ghc-proposals.readthedocs.io/en/latest/proposals/0370-modifiers.html>`_,
  `#378 (Dependent Type Design) <https://ghc-proposals.readthedocs.io/en/latest/proposals/0378-dependent-type-design.html>`_,
  and local drafts ``specs/logical-equality.rst``, ``specs/sized-types.rst``,
  ``specs/prop-types.rst``, ``specs/stratified-types.rst``, and
  ``specs/noncomputable-types.rst``.

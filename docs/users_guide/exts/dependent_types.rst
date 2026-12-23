.. _dependent-types:

Dependent types
===============

.. extension:: DependentTypes
    :shortdesc: Enable the GHC Proposal #378 Dependent Haskell extension bundle.

    :implies: :extension:`GADTs`, :extension:`DataKinds`,
              :extension:`PolyKinds`, :extension:`TypeOperators`,
              :extension:`RankNTypes`, :extension:`ScopedTypeVariables`,
              :extension:`TypeApplications`, :extension:`TypeAbstractions`,
              :extension:`StandaloneKindSignatures`, :extension:`EmptyCase`,
              :extension:`Modifiers`, :extension:`RequiredTypeArguments`,
              :extension:`ExplicitNamespaces`
    :since: 10.2
    :status: Experimental

    Enable Dependent Haskell (`GHC Proposal #378`_) and its companion
    extensions. Enabling this extension also enables
    :ghc-flag:`-fwrite-source-equations` by default.

.. extension:: LogicalTypes
    :shortdesc: Enable logical argument modes and checked equality reflection.
    :implies: :extension:`Modifiers`
    :status: Experimental

    Write ``Bool %L -> Bool`` to require a logical Boolean argument.
    For example, a caller can pass ``True`` or forward another logical Boolean.
    The default mode is programmatic. Write ``%P`` to select it explicitly.
    The result of either function can diverge.

    The argument type must be closed and structural. The result type can be
    any type with no quantifier or constraint. It can mention type variables,
    and it can be a function type. For example, ``Nat %L -> Maybe a`` and
    ``Nat %L -> b -> Handle a %1 -> (b, Handle a)`` are valid. A logical
    declaration also requires a closed structural result.

    The argument type can also be an indexed proof type. For example::

        data Lt (k :: Nat) (n :: Nat) where
          LtZero :: forall (m :: Nat). Lt Zero (Succ m)
          LtSucc :: forall (k :: Nat) (m :: Nat). Lt k m -> Lt (Succ k) (Succ m)

        readAt :: forall k n a. Lt k n %L -> Idx k -> MArr n a %1 -> (Ur a, MArr n a)

    A caller passes a complete tree of constructors, such as
    ``LtSucc LtZero``, a variable that a logical arrow binds, or a constant of
    the same module whose definition is such a tree. GHC rejects ``undefined``,
    a programmatic variable, and the result of a call. A proof can use an
    equation that an enclosing pattern match gives. It cannot use an equation
    from a constraint. So the body can rely on ``k < n`` and does not have to
    evaluate the proof. This assumes that no module of the program uses
    :ghc-flag:`-fdefer-type-errors`.

    GHC checks each proof one time, before it optimises the module. After the
    check, a proof is ordinary code. If a function does not inspect its proof,
    GHC with optimisation does not build the proof at run time. A logical number,
    such as ``k`` in ``foreach (k %L :: Nat) -> Idx k -> ..``, stays a parameter if
    the type of another parameter mentions it.

    Two things protect an unsafe operation.

    The first one is the order of evaluation. GHC runs an operation that can
    fail, such as a read, only after each match and each test that the source has
    around it::

        case lemma n of Refl -> readAt LtZero i m

    Here ``LtZero`` is a proof for the type of ``i`` only if ``lemma n`` gives
    ``Refl``. If ``lemma n`` fails, the program stops before the read. GHC can
    compute the read one time for all steps of a loop, but only when a step needs
    it. ``seq`` gives no order of evaluation.

    The second one is ``requires#``. The evidence of a proof can fail without a
    match in the source, for example an equality from the dictionary of a class.
    GHC does not evaluate evidence that nothing uses. So an unsafe operation must
    name the proof that makes it safe. Write ``requires# p x``, where ``x`` is an
    operand of the operation::

        readAt p (UnsafeIdx i) (UnsafeMArr m) =
          case runRW# (readArray# (requires# p m) i) of
            (# _, x #) -> (Ur x, UnsafeMArr m)

    Then the program evaluates the evidence before it reads. The result of
    ``requires# p x`` is ``x``, and it has no cost at run time. ``GHC.Exts`` exports
    ``requires#``.

    GHC warns if a function does not use its proof. See
    :ghc-flag:`-Wunused-logical-proofs`. A test in an ``if`` expression gives no
    proof.

    A proof fixes the index in the types of the other arguments. If you build a
    constructor again next to a proof, as in ``step p (SSucc j)``, GHC can miss
    an optimisation of that call. Pass the matched value itself:
    ``loop p k@(SSucc j) = .. step p k ..``.

    The safety of a read also depends on each total equality that the types of
    its operands use. GHC can erase a call of a function that returns an equality,
    if the totality checker accepts the function. Then a match on the result tests
    nothing at run time. The totality checker cannot exclude a paradox from
    ``Type :: Type``, so a function without recursion can have the verdict
    ``total`` and still never give a result. With
    :ghc-flag:`-fno-erase-total-proofs`, GHC keeps each call, and such a program
    stops or runs on before it reads. The check of a ``%L`` proof does not use the
    verdicts of the totality checker.

    GHC trusts ``unsafeCoerce``. An equality that a program makes with
    ``unsafeCoerce`` counts as evidence after a match on it.

    Two things do not work yet:

    * A proof cannot be the result of a call, as in ``readAt (weaken p) i m``. Use
      a proposition with a constructor for the step that the program needs. For a
      lemma that returns an equality, match on ``Refl`` and pass ``Refl`` in that
      branch.
    * A program cannot use a proof that it finds at run time, for example in a
      field of ``Maybe (Lt k n)``. Test with a function to ``Bool`` and take the
      equation as a constraint. The match on the test gives this constraint::

        readIf :: forall k n a. (lt k n ~ True) => Idx k -> Arr n a -> a
        readIf (UnsafeIdx i) (UnsafeArr a) =
          case indexArray# (requires# (Refl :: lt k n :~: True) a) i of (# x #) -> x

    An indexed proof type is a ``data`` type. Each of its parameters has a
    closed structural kind, such as ``Nat``. Each constructor field is again an
    indexed proof type. A constructor cannot have a context, or an existential
    variable that its result type does not mention. An index in the signature
    cannot contain a type family application. A logical declaration cannot
    have a parameter of this form yet. For example, GHC refuses
    ``weaken :: %L forall k n. Lt k n %L -> Lt k (Succ n)``.

    Use ``GHC.TerminationMode.reflectEq proof body`` to check a proof before
    using its equality in the body. An ordinary case on ``Refl`` brings the
    equality into scope. The proof call is subject to
    :ghc-flag:`-ferase-total-proofs`. A client can call an imported logical
    function with either extension disabled. Its argument must satisfy the
    mode in the interface. Add :extension:`DependentTypes` to write a
    ``foreach`` binder with a logical argument.

    A logical parameter binds a variable. Match on this variable with ``case``
    in the body. A constructor pattern in the equation, a pattern with a type
    signature, ``\case`` and ``\cases`` are not possible yet. A logical argument
    is a constructor tree, a value with a certificate, or a variable that a
    logical arrow binds. A field that a match on a logical variable binds, a
    ``let`` that renames a logical variable, and a pattern synonym are not
    logical arguments yet. GHC reports each of these forms at the source.

    In a programmatic module with :extension:`LogicalTypes`, a fully applied
    unary call to a named, monomorphic function with no class constraints
    can evaluate an ordinary Boolean argument. The result type must be closed
    and structural. The check expands type synonyms. For example, with
    ``report :: Bool %L -> Maybe Bool``, ``report (Map.null m)`` evaluates
    ``Map.null m`` when demanded. The contents of the map retain their usual
    laziness. An unused call stays lazy.

    This rule applies outside Quick Look inference. See
    :ref:`impredicative-polymorphism`. For this example with
    :extension:`LogicalTypes` alone, enabling :extension:`ImpredicativeTypes`
    makes Quick Look reject the logical arrow before it checks the operand.
    This includes ``report True``. The example compiles when
    :extension:`DependentTypes` is also enabled.

    If an imported ``curried`` has type ``Bool %L -> Bool %P -> Bool``, the
    partial call ``curried b`` still requires static evidence that ``b`` is
    finite. Static evidence is also required for calls that instantiate a
    type parameter, even implicitly, for erased arguments, and in logical
    declarations.

    A logical argument of a closed container type requires a finite value
    in every field. This includes nested keys, elements, and subtrees in
    ``Map Bool [Bool]``, ``Set [Bool]``, ``IntMap [Bool]``, and ``IntSet``.
    A programmatic traversal can check every field and pass the rebuilt
    value to a logical continuation. A continuation can use that value in
    an erased index. That index identifies the delivered value. Nominal
    equality to the original input needs separate evidence. A strict
    container API or an arbitrary ``NFData`` instance supplies a runtime
    operation. The logical boundary still requires a checked finite value. See
    :ref:`logical-container-arguments` for an example.

.. extension:: LogicalData
    :shortdesc: Check the formation of logical datatypes.
    :implies: :extension:`LogicalTypes`
    :status: Experimental

    Check local data and newtype declarations for strict positivity, guarded
    recursion, and predicative constructor fields. Use
    ``{-# PROGRAMMATIC T #-}`` to select ordinary checking for a datatype.

.. extension:: Logical
    :shortdesc: Make value arrows and definitions logical by default.
    :implies: :extension:`LogicalData`
    :status: Experimental

    Make each unmarked value arrow and each unmarked top-level definition
    logical, as if they had the mode ``%L``. Write ``%P`` to choose the
    programmatic mode. This extension changes only these defaults, as
    :extension:`Strict` does for bindings. See :extension:`LogicalTypes` for the
    meaning of the modes, and :ref:`logical-declarations`.

    The default for an arrow also applies to a named, annotated binder such as
    ``foreach (b :: Bool) ->`` in the leading visible ``foreach`` telescope of a
    complete top-level value signature without outer type quantifiers. A binder
    with domain ``Type`` keeps the type-witness interpretation.

    These two modules have the same meaning::

        {-# LANGUAGE DependentTypes, Logical #-}
        module Proofs where
        import Data.Type.Equality ((:~:)(Refl))

        reflexive :: foreach (b :: Bool) -> b :~: b
        reflexive _ = Refl

        {-# LANGUAGE DependentTypes, LogicalData, LogicalTypes #-}
        module Proofs where
        import Data.Type.Equality ((:~:)(Refl))

        reflexive :: %L foreach (b %L :: Bool) -> b :~: b
        reflexive _ = Refl

.. _logical-declarations:

Logical declarations
--------------------

With :extension:`LogicalTypes`, the signature of a top-level value can have a
mode. ``f :: %L T`` says that ``f`` is a logical declaration. GHC checks that the
definition gives a finite value or a proof for all logical arguments, and it
reports an error at the definition. An importer can then rely on the result.
``f :: %P T`` says that ``f`` is an ordinary definition. This is the default
without :extension:`Logical`. For a definition without a signature, write
``{-# PROGRAMMATIC f #-}``.

One module can have logical declarations and ordinary functions that use them::

    reuse :: %L foreach (m %L :: Mode) -> (m :~: Open) %L -> m :~: Open
    reuse _ eq = eq

    send :: foreach (m %L :: Mode) (eq :: m :~: Open) -> Channel m -> Int -> IO ()
    send m eq channel i = case eq of Refl -> case reuse m Refl of Refl -> ..

A ``%P`` parameter of a logical declaration supplies no evidence. The definition
can ignore it. A logical declaration can use another definition only if that one
is logical too, or if its result has a certificate.

The result of a logical declaration remains available to importers when the
export list hides the source body. The interface still withholds the source
equations. A module with a logical declaration cannot use plugins, ``TRUSTED``,
deferred type errors or Template Haskell.

This implementation checks signed, first-order definitions over closed
structural types. It supports nonrecursive dependencies with checked
logical results. Programmatic declarations can use general ``forall``
and ``foreach`` signatures. A logical declaration with a ``forall`` or with an
indexed proof type as a parameter is not possible yet.

A checked declaration can return a lifted equality over a closed
enumeration without an equality parameter. With :extension:`DependentTypes`,
the declaration can take one retained logical index. For example::

    boolReflexive :: %L foreach (b %L :: Bool) -> b :~: b
    boolReflexive _ = Refl

    trueReflexive :: %L True :~: True
    trueReflexive = boolReflexive True

GHC checks both declarations under their own premises. The body of
``trueReflexive`` can use the checked result of ``boolReflexive True``.

A checked proof can also take retained indices over closed enumerations
and an equality witness. For example, suppose a module exports the
following equations with ``andBool (..)``::

    andBool :: Bool -> Bool -> Bool
    andBool True b  = b
    andBool False _ = False

In a module with :extension:`LogicalTypes`, :extension:`DependentTypes` and
:extension:`EmptyCase`, import ``andBool (..)``, ``(:~:)(Refl)`` from
``Data.Type.Equality``, and ``Tuple2`` from ``GHC.Tuple``. The following
proof recovers both operands from a true conjunction::

    andBoolSound :: %L foreach (a %L :: Bool) (b %L :: Bool)
                 -> (andBool a b :~: True) %L -> Tuple2 (a :~: True) (b :~: True)
    andBoolSound True  True  _  = (Refl, Refl)
    andBoolSound True  False eq = case eq of {}
    andBoolSound False _     eq = case eq of {}

On either false branch, the type of ``eq`` reduces to ``False :~: True``.
No constructor has that type. The empty case evaluates its scrutinee,
so GHC also requires a logical witness. This requirement applies to a
call at ``True True`` even though that equation ignores the witness.

GHC checks both fields of the result. A separately compiled logical
caller can use both equalities when the provider hides the proof body.
For example, it can match the pair and then match each field on ``Refl``.
A provider that exports only an ordinary totality verdict cannot supply
this checked result. A logical equality argument still requires ``Refl``
or a variable bound by a logical arrow. To pass a named proof such as
``trueReflexive``, match it on ``Refl`` and pass ``Refl`` in that branch.

A signed logical declaration can also return a pointwise equality at
a retained logical index. For example, suppose ``plus`` recurses on
its first argument. With :extension:`DependentTypes`, import ``funext``
and ``funextAt`` from ``GHC.TerminationMode`` and write::

    project :: %L foreach (n %L :: Nat) -> plus n Z :~: n
    project n =
      funext @(\n -> plus n Z) @(\n -> n)
        (let prove :: foreach (m %L :: Nat) -> plus m Z :~: m
             prove Z     = Refl
             prove (S m) = case prove m of Refl -> Refl
         in prove)
        (\w -> funextAt w n)

Both type lambdas have the expected logical arrow kind. Here the type of
``plus`` fixes that kind to ``Nat %L -> Nat``. A named endpoint can
declare the same kind explicitly. An ordinary client can use the
exported ``project`` at any checked logical ``Nat``.

.. _GHC Proposal #267: https://github.com/ghc-proposals/ghc-proposals/pull/267
.. _GHC Proposal #378: https://github.com/ghc-proposals/ghc-proposals/blob/master/proposals/0378-dependent-type-design.rst
.. _GHC Proposal #473: https://github.com/ghc-proposals/ghc-proposals/pull/473
.. _GHC Proposal #523: https://github.com/ghc-proposals/ghc-proposals/pull/523

.. extension:: ExistentialTypes
    :shortdesc: Alias for :extension:`DependentTypes` enabling first-class existential quantification.

    :implies: :extension:`GADTs`, :extension:`DataKinds`,
              :extension:`PolyKinds`, :extension:`TypeOperators`,
              :extension:`RankNTypes`, :extension:`ScopedTypeVariables`,
              :extension:`TypeApplications`, :extension:`TypeAbstractions`,
              :extension:`StandaloneKindSignatures`, :extension:`EmptyCase`,
              :extension:`Modifiers`, :extension:`RequiredTypeArguments`,
              :extension:`ExplicitNamespaces`
    :since: 10.2
    :status: Experimental

    Enable first-class existential quantification (``exists``,
    `GHC Proposal #473`_). In this compiler, :extension:`ExistentialTypes` is
    an alias of :extension:`DependentTypes`: both names share one extension
    state bit and enable the same companion-extension bundle and
    :ghc-flag:`-fwrite-source-equations` default. Disabling
    ``-XNoExistentialTypes`` also disables :extension:`DependentTypes`.

    This feature follows the current text of draft proposal #473
    (pull request head ``72de21d16a``). The proposal is not accepted.
    Its design, and thus this extension, can change.

.. extension:: ExtendedLet
    :shortdesc: Alias for :extension:`DependentTypes` enabling local let bindings in types and local type synonyms in terms.

    :implies: :extension:`GADTs`, :extension:`DataKinds`,
              :extension:`PolyKinds`, :extension:`TypeOperators`,
              :extension:`RankNTypes`, :extension:`ScopedTypeVariables`,
              :extension:`TypeApplications`, :extension:`TypeAbstractions`,
              :extension:`StandaloneKindSignatures`, :extension:`EmptyCase`,
              :extension:`Modifiers`, :extension:`RequiredTypeArguments`,
              :extension:`ExplicitNamespaces`
    :since: 10.2
    :status: Experimental

    Enable local ``let ... in ...`` bindings in types and nonrecursive local
    ``type`` synonyms inside term-level ``let`` and ``where`` blocks
    (`GHC Proposal #523`_). In this compiler, :extension:`ExtendedLet` is an
    alias of :extension:`DependentTypes`: both names share one extension state
    bit and enable the same companion-extension bundle and
    :ghc-flag:`-fwrite-source-equations` default. Disabling
    ``-XNoExtendedLet`` also disables :extension:`DependentTypes`.

    This feature follows the current text of draft proposal #523
    (pull request head ``f7861dfa72``). The proposal is not accepted and its
    pull request is closed. Its design, and thus this extension, can change.

.. extension:: ClassMethodHeaders
    :shortdesc: Allow visible class variables in class method headers.

    :implies: :extension:`RequiredTypeArguments`
    :since: 10.2
    :status: Experimental

    Allow class method declarations to bind class parameters visibly on the
    left of ``::`` (`GHC Proposal #267`_). Enabling
    :extension:`ClassMethodHeaders` is independent of
    :extension:`DependentTypes`::

        {-# LANGUAGE ClassMethodHeaders #-}

        class Bits b where
          bitSize b :: Int

        instance Bits Int where
          bitSize Int = 64

        width :: Int
        width = bitSize Int

    Instance equations and default methods accept constructor type patterns,
    type-variable patterns, and wildcards (including named wildcards).
    :extension:`DeriveAnyClass`, :extension:`GeneralizedNewtypeDeriving`, and
    ``hs-boot`` files preserve method headers. Proposal #267 is not accepted
    upstream, so this syntax can change.

    With :extension:`DependentTypes`, a method with one value operand can
    appear in a type with its specified parameters in header order. For
    example, the method header ``pick @b @a :: a -> Bool`` lets a type
    contain ``pick @Label @Key x``. The class predicate still has order
    ``Pick Key Label``. GHC can reduce the call when it selects a certified
    instance. An eligible scoped dictionary can remain abstract in the
    index. A certified ground call with one value operand can also supply
    required class parameters. A header ``pickRequired b @a :: a -> Bool``
    accepts ``pickRequired Label @Key x`` in a type. Write the required
    parameter without ``@``, as in an ordinary call. The same spelling works
    on a retained argument with a unique scoped dictionary or a unique
    superclass projection. The result then depends on that dictionary.
    A scoped method can take several retained arguments. For example, with
    ``Eq a`` in scope and retained ``x`` and ``y`` of type ``a``, the type
    can use ``x == y`` as an abstract index of kind ``Bool``.
    The selector can also have its own type parameters. With ``Functor f``
    in scope, a retained ``g :: Bool -> Bool`` and a retained ``xs :: f Bool``,
    the type can use ``fmap g xs`` as an abstract index of kind ``f Bool``.
    For example, if the selected instance defines ``convert True = 7`` at
    result type ``Int``, a call with that instance can refine the index to
    ``(7 :: Int)``. This works through a superclass constraint as well.
    An alias can supply just the type arguments, as in
    ``alias = direct @a @b``. The alias uses the dictionary in scope for
    ``Convert a b`` when it later receives its retained argument.
    Closed calls can also use a stock or overridden method from the same
    module. For instance, if ``Colour`` derives ``Ord`` and declares
    ``Red`` before ``Blue``, GHC can prove ``compare Red Blue :~: LT``.
    A GADT pattern can also fix a type argument before GHC selects an
    instance. For example, a branch with only the equality ``a ~ Bool``
    can use the ``Size Bool`` instance for a retained call at ``a``.
    A pattern that supplies a ``Size Bool`` dictionary uses its methods.

GHC disables :extension:`DependentTypes` by default. Enabling
:extension:`DependentTypes` turns on :ghc-flag:`-fwrite-source-equations` by
default. Pass :ghc-flag:`-fno-write-source-equations` to disable
source-equation publication. Place a ``No...`` flag or pragma after
:extension:`DependentTypes` to override any implied extension.

:extension:`DependentTypes` does not imply :extension:`NoListTuplePuns`, so
adding it to a module or to the extensions of a package keeps list and tuple
syntax such as ``main :: IO ()``. A module that writes lists or tuples as
values in types, as in ``Vec a [1, 2]`` or ``f (x, y)``, enables
:extension:`NoListTuplePuns` itself, or writes the promoted forms ``'[1, 2]``
and ``'(x, y)``.

These extensions enable ``foreach``, ``exists``, and ``some`` in types, and
``foreach`` also in required type argument positions. With
:extension:`UnicodeSyntax`, ``∏`` (``U+220F``) is an alias for ``foreach``.
Telescopes in ``forall``, ``foreach``, ``exists``, and ``some`` accept
shared-type binder groups such as ``(m n p :: Nat)`` and ``{m n p :: Nat}``.

GHC compiles dependent definitions to a native dependent Core representation.
Module interfaces record retained binders with scoped local identifier names.
An ordinary ``Haskell2010`` or ``GHC2024`` module can import and call dependent
functions without enabling :extension:`DependentTypes`. GHCi loads dependent
modules as interpreted source or bytecode and preserves local declarations
across commands.

.. _logical-container-arguments:

Validating logical container arguments
--------------------------------------

Use a programmatic function to check a value that may contain unevaluated
components. For example, with :extension:`LogicalTypes` enabled and
``L`` imported from ``GHC.TerminationMode``, check a list before passing
it to a logical continuation::

    validateBits :: [Bool] -> ([Bool] %L -> Bool) -> Bool
    validateBits input done = case input of
      [] -> done []
      bit : rest -> case bit of
        False -> validateBits rest (\bits -> done ((:) False bits))
        True  -> validateBits rest (\bits -> done ((:) True bits))

This traversal enters the continuation only after it has matched every
list constructor and every Boolean. An exception in a list element
prevents entry even if the continuation uses the list only in a type.
A container traversal can use the same function for a list-valued key or
payload. Match the actual container constructors and rebuild each node
from the checked fields. Rebuilding keeps the stored sizes, keys and
payloads. The container library remains responsible for ordering and
balance. The logical domain check accepts supported machine scalar fields
and their unpacked representations. It covers regular recursive data.
It also covers closed unary recursive datatypes that store their parameter
in a direct field and wrap the parameter in a checked nonrecursive product
at a recursive edge. This covers the ``FingerTree (Node a)`` middle branch
of the ``containers`` representation.

A checked constructor tree can supply a ``Seq [Bool]`` field of an
ordinary datatype. ``Seq [Bool]`` by itself remains outside the domain
because it is a newtype. A polymorphic traversal that rebuilds a sequence
still needs a checked finite-value premise for its result before it can
enter a logical continuation.

For ``Seq [Bool]``, a programmatic traversal can check every element of
the sequence's list view. It can then pass the reconstructed ``[[Bool]]``
to a separately compiled builder with a certified logical result. Compile
the builder with :extension:`LogicalTypes` and :ghc-flag:`-fwrite-totality`
to record the evidence for the caller.
The caller must supply a finite argument to the builder. The result
reconstructs the element order and size in a new sequence. The checker
does not identify the new sequence with the original input in a type.

Quantifiers, telescopes, and visibility
---------------------------------------

Dependent Haskell provides four explicit function quantifiers alongside
``c =>`` and ``t1 -> t2``, plus two existential and dependent-sum quantifiers:

- ``forall a.``: erased at runtime and invisible at call sites.
- ``forall a ->``: erased at runtime and visible (required) at call sites
  (see :ref:`required-type-arguments`).
- ``foreach a.``: retained at runtime and invisible at call sites.
- ``foreach a ->``: retained at runtime and visible (required) at call sites.
- ``some (a :: k) | body`` (and ``some (a :: k). body``): retained dependent
  sum (``GHC.Sigma.Sigma``).
- ``exists (a :: k). body`` (and ``exists (a :: k) | body``): erased
  existential package (``GHC.Exists``).

Telescope binders in ``foreach`` follow the same syntactic rules as ``forall``:

- Shared-type binder groups ``(m n p :: Nat)`` and ``{m n p :: Nat}`` expand in
  source order across ``forall``, ``foreach``, ``exists``, and ``some``.
- Unannotated binders ``foreach a ->``, ``foreach m n.``, and ``foreach {n}.``
  infer their domain type from uses in the body.
- Wildcard binders ``foreach (_ :: t1) -> t2`` and ``foreach _ -> t2`` require
  call arguments in the static subset without binding a name in ``t2``.
- With :extension:`UnicodeSyntax`, ``∏`` (``U+220F``) stands for ``foreach`` in
  both ``∏ (n :: Nat) ->`` and ``∏ (n :: Nat).``.
- Required type arguments accept ``foreach`` and ``∏`` directly in term
  syntax without a ``type`` herald. ``exists`` and ``some`` are ordinary
  variables in term syntax, so write ``f (type (exists n. Vec Int n))`` or
  ``f @(exists n. Vec Int n)``.

A signature that starts with an invisible ``foreach .`` obeys the
forall-or-nothing rule, as one that starts with an invisible ``forall .``:
GHC quantifies no type variable implicitly there. So write
``vReplicateImplicit :: forall {a}. foreach (n :: Nat). a -> Vec a n``, or
bind ``a`` with ``forall a.`` before or after the ``foreach``. GHC Proposal
#378 shows the signature without ``forall {a}.`` in its section 4.8; that
example contradicts its section 4.14 and accepted proposals #99 and #155. A
signature that starts with a visible ``foreach ->`` quantifies its free type
variables implicitly, before the ``foreach``, as specified variables.

Invisible ``foreach (n :: Nat).`` binders have specified visibility by default.
Callers can omit the argument for inference or pass an explicit override with
``@arg``. GHC infers an omitted argument from the declared types of the later
value arguments. When these do not determine it, GHC uses the expected result
type of the call, in checking mode only. Thus
``vReplicateImplicit 'x' :: Vec Char (Succ (Succ Zero))`` works, and so does the
recursive call in ``case n of { Zero -> VNil; Succ _ -> VCons x (vReplicateImplicit x) }``. Equations and lambdas can bind or pattern-match specified invisible
retained arguments with ``@pat``, or omit ``@pat`` to keep the signature binder
name in scope::

    {-# LANGUAGE DependentTypes #-}

    vReplicateImplicit :: forall {a}. foreach (n :: Nat). a -> Vec a n
    vReplicateImplicit @Zero     _ = VNil
    vReplicateImplicit @(Succ k) x = VCons x (vReplicateImplicit @k x)

    quickLength :: forall a. foreach (n :: Nat). Vec a n -> Nat
    quickLength @_ @n _ = n

    -- The reversed order also works.
    quickLength' :: foreach (n :: Nat). forall a. Vec a n -> Nat
    quickLength' @n @_ _ = n

    skipInferred :: forall a. foreach {m :: Nat}. foreach (n :: Nat).
                    Vec a m -> Vec a n -> (Nat, Nat)
    skipInferred @_ @n _ _ = (m, n)

Brace-delimited ``foreach {m :: Nat}.`` binders have inferred specificity.
Explicit ``@arg`` call overrides and ``@pat`` equation patterns skip ``{...}``
binders.

Template Haskell preserves the multiplicity and specificity of named
``foreach`` binders with an explicit domain. In ``ForEachT``, the visibility
is ``Nothing`` for a required binder or ``Just`` its specificity for an
invisible binder. The type fields give the multiplicity, domain, and result.
The binder scopes over the result only. ``forEachT`` constructs an unrestricted
binder. ``forEachWithT`` takes the multiplicity and specificity explicitly.

When a retained binder has kind ``Type``, the bound name stays in scope as a
type variable in type positions and required type arguments. At runtime, GHC
passes ``Typeable`` evidence for that binder. Call sites accept unadorned type
expressions in the static subset as well as ``(type T)``::

    the :: forall (a :: Type) -> a -> a
    the _ x = x

    ex5 :: foreach (a :: Type) -> a -> a
    ex5 a x = the a (x :: a)

    sample :: (Int, Maybe Char)
    sample = (ex5 Int 42, ex5 (Maybe Char) (Just 'z'))

Inside the body of a ``foreach (a :: Type) ->`` function, ``case`` expressions
can match the runtime ``Type`` witness directly using unadorned type patterns,
optionally followed by a catch-all branch::

    describeType :: foreach (a :: Type) -> Maybe a
    describeType a = case a of
      Int    -> Just 12
      Bool   -> Just True
      [Char] -> Just "ok"
      _      -> Nothing

``Type`` is open, so a type case without a catch-all branch can never be
exhaustive. Such a case is accepted like any other incomplete match: GHC warns
under :ghc-flag:`-Wincomplete-patterns`, and a type that matches no
alternative raises a pattern-match failure at runtime. Use
``-Werror=incomplete-patterns`` to require a catch-all branch.

Required type arguments (``T2T``) also accept left and right operator sections,
including sections that capture enclosing ``foreach`` runtime binders::

    congRightPlus :: forall (m :: Nat) (n :: Nat).
                     foreach (p :: Nat) -> m :~: n -> (m + p) :~: (n + p)
    congRightPlus p eq = cong (+ p) eq

With :extension:`LinearTypes`, ``foreach`` binders accept explicit linear and
multiplicity-polymorphic annotations ``foreach (x %1 :: a) ->`` and
``foreach (x %m :: a) ->``::

    dupInTypeLinear :: foreach (n %1 :: Nat) -> Proxy '(n, n) -> Nat
    dupInTypeLinear n Proxy = n

Type-level occurrences of ``n`` are erased and do not consume runtime
multiplicity. Term-level occurrences of ``n`` must satisfy the declared
multiplicity ``%1`` or ``%m``.

Dependent pattern matching and retained arguments
-------------------------------------------------

A ``foreach`` binder retains a value argument whose identity can occur in later
parameter types and the result type::

    {-# LANGUAGE DependentTypes #-}

    keep :: foreach (b :: Bool) -> Select b -> Select b
    keep _ x = x

Here ``Select`` denotes a type family indexed by ``Bool``. The argument ``b`` is
an ordinary runtime Boolean. Under Haskell's non-strict semantics, calling
``keep`` does not force ``b``. In a module with :extension:`Strict`, the
wildcard has the same demand as a named argument.

Constructor equations specialize dependent argument and result types::

    choose :: foreach (b :: Bool) -> Select b
    choose True  = 42
    choose False = False

    observe :: foreach (b :: Bool) -> Select b -> String
    observe True  n = show (n :: Int)
    observe False p = if p then "True" else "False"

The domain can be any closed lifted algebraic datatype, GADT, parameterized
container, function type, or ``Type``::

    {-# LANGUAGE DependentTypes, TypeFamilies #-}

    data Nat = Z | S Nat

    data Vec a (n :: Nat) where
      VNil  :: Vec a Z
      VCons :: a -> Vec a n -> Vec a (S n)

    type family Add (n :: Nat) (m :: Nat) where
      Add Z     m = m
      Add (S n) m = S (Add n m)

    replicateNative :: forall a. foreach (n :: Nat) -> a -> Vec a n
    replicateNative n x = case n of
      Z   -> VNil
      S k -> VCons x (replicateNative k x)

    headNative :: forall a. foreach (n :: Nat) -> Vec a (S n) -> a
    headNative _ (VCons x _) = x

    successorHead :: foreach (n :: Nat) -> Int
    successorHead n = headNative n (replicateNative (S n) 42)

    appendVec :: Vec a n -> Vec a m -> Vec a (Add n m)
    appendVec VNil         ys = ys
    appendVec (VCons x xs) ys = VCons x (appendVec xs ys)

    appendNative :: forall a. foreach (n :: Nat) (m :: Nat)
                 -> Vec a n -> Vec a m -> Vec a (Add n m)
    appendNative _ _ xs ys = appendVec xs ys

    appendAfterSuccessor :: foreach (n :: Nat) (m :: Nat)
                         -> Vec Int (S n) -> Vec Int m -> Vec Int (Add (S n) m)
    appendAfterSuccessor n = appendNative @Int (S n)

``headNative`` does not inspect its ``Nat`` argument. In GHCi, enable
``:seti -XDependentTypes`` to define and apply retained functions at the prompt::

    ghci> let fill :: foreach (n :: Nat) -> Vec Bool n; fill n = replicateNative n True
    ghci> toList (fill 2)
    [True,True]

A ``let`` statement at the GHCi prompt does not certify a large elimination,
so a later type cannot reduce its calls. Write the definition in declaration
form, without ``let``, to use it in types.

Dependent definitions require an explicit value signature. Signatures allow
outer and inner erased ``forall`` binders, visible and invisible ``foreach``
binders, unannotated and wildcard ``foreach`` binders, ``Type`` domains,
function domains, lifted algebraic or indexed GADT domains, and lifted newtype
domains. GHC accepts lifted newtypes in ``foreach`` binders, retained
constructor fields, dependent records, and fields of structural datatypes. An
unbanged newtype pattern such as ``MkN x`` or ``~(MkN x)`` stays lazy and does
not refine the index. Matching an inner algebraic constructor (such as
``MkN Zero`` or ``MkN (Succ k)``) or adding a strict bang (``!(MkN x)``,
``MkN !x``, or ``-XStrict``) forces the value to WHNF and refines the index.
Representational ``coerce`` does not produce nominal index equalities. GHC
rejects unboxed ``foreach`` domains, both in signatures and in retained
constructor fields, with ``GHC-83605``. A retained constructor field can also
have a closed ordinary data type such as ``Int`` as its domain, for example
``MkT :: foreach (b :: Int) -> Proxy b -> T``. Such a field is an opaque value:
its index is the local runtime variable, and an equation can bind it only with
a variable or a wildcard. Retained GADT constructors support
existential ``forall`` binders, class and equality constraints, and visible or
invisible ``foreach`` fields. Class and equality constraints can precede
or follow a retained field. A constraint can mention binders to its
left. Matching the constructor brings its constraints into scope in
the same order as the declaration.

A constructor of a checked data family instance promotes with the public
family application as its result kind. For example::

    data family Choice (b :: Bool)
    data instance Choice b where
      Choose :: foreach (b :: Bool) -> Choice b

    type Picked = 'Choose 'True  -- kind Choice 'True

Constructors of poly-kinded instances, unlifted instances, and
representation-polymorphic newtype instances can also promote. In a lifted
data instance, a retained constructor can have existential type binders,
erased binders or nominal equalities after a field, and GADT result
refinements. Proposal #547 excludes constructors with any written context
from promotion. ``DependentTypes`` permits the post-field nominal equality
case and rejects written class constraints and prefix contexts.
Promotion of a positional retained telescope also requires lazy fields.
A runtime constructor can unpack a strict indexed product payload before
or after a post-field binder.

An erased type binder can appear after a retained field. A late type
variable can also index the result when the resulting equality preserves
the kind of that index. For example, the result index here has kind
``Type``::

    data Sized a where
      Pack :: foreach (n :: Nat) -> forall a. Vec a n -> Sized a

    getSize :: Sized a -> Nat
    getSize (Pack n @element _) = n

Write a type pattern at the binder's position. For ``forall a.`` that
pattern is ``@a``. For a required ``forall a ->`` the pattern is ``a``.
A result index can also be a late type variable or a monotype mentioning
a late type variable when earlier result equalities relate the two kinds
by nominal lifting. For example, the result here refines its first index
to the retained ``n``. That equality relates the kinds of the second
index::

    type At :: forall (n :: Nat) -> Fin n -> Type
    data At n i where
      At :: foreach (n :: Nat) -> forall (i :: Fin n) -> At n i

    type AtM :: forall (n :: Nat) -> Maybe (Fin n) -> Type
    data AtM n m where
      AtM :: foreach (n :: Nat) -> forall (i :: Fin n) -> AtM n (Just i)

GHC binds both result proofs after ``n`` and ``i`` in the worker.
The pattern-match checker can miss redundant or inaccessible
branches that it could identify with a transported result equality.
It can also report an incomplete match if that equality would rule
out a constructor. GHCi inspects the pointer fields of these
constructors at abstract types. The heap erases the type and proof
binders required to reconstruct their field types.

A constructor without ``foreach`` fields accepts nested ``forall``
binders and contexts in any order (GHC Proposal #402). This requires
:extension:`DependentTypes`. With the extension off, a ``forall`` or
context after a context or field reports ``GHC-71492``. An alias of a
retained function requires a complete signature.

Constructor equations can match one or more ``foreach`` columns, including
nested constructor patterns (such as ``S (S k)``) and catch-all ``_`` fallback
rows. Later GADT or value arguments can distinguish equations or refute
impossible constructor combinations without writing absurd clauses. GHC checks
pattern coverage and redundancy with the standard warnings
(:ghc-flag:`-Wincomplete-patterns` and :ghc-flag:`-Woverlapping-patterns`), as
for any other function. A missing equation makes the function partial; it is
not an error. A retained constructor equation can have guards. The
pattern-match checker decides coverage. For example::

    fromListExact :: foreach (n :: Nat) -> [a] -> Maybe (Vec a n)
    fromListExact Z     []       = Just VNil
    fromListExact Z     (_ : _)  = Nothing
    fromListExact (S _) []       = Nothing
    fromListExact (S n) (x : xs) = VCons x <$> fromListExact n xs

    fillIf :: foreach (n :: Nat) -> Bool -> Vec Int n
    fillIf Z     _ = VNil
    fillIf (S m) b
      | b         = VCons 1 (fillIf m b)
      | otherwise = VCons 0 (fillIf m b)

An equation can omit a combination of constructors when a later argument has
no possible constructors for it. The later argument must have a constructor
pattern in at least one equation. In the following function, the rows
``Z (S _)`` and ``(S _) Z`` are impossible, because ``Refl`` needs ``m ~ n``::

    zipSame :: foreach (m n :: Nat) -> Vec a m -> Vec b n -> m :~: n -> Vec (a, b) m
    zipSame Z     Z     VNil         VNil         Refl = VNil
    zipSame (S m) (S n) (VCons x xs) (VCons y ys) Refl = VCons (x, y) (zipSame m n xs ys Refl)

If no equation matches, the function evaluates these arguments from left to
right before it reports the pattern-match failure. Thus ``zipSame Z (S Z) VNil
(VCons 1 VNil) undefined`` evaluates ``undefined``, as an empty ``case`` on the
proof would do. A wildcard or a lazy pattern in every equation does not
evaluate its argument; then GHC reports the rows as missing.

Source ``case`` expressions refine a named local retained index (or checked
function-application scrutinee) when GHC checks the result type, and refine
referenced local bindings whose types mention that index. Dependent ``case``
branches accept flat and nested constructor patterns and catch-all ``_``
fallback rows. A ``case`` can omit a constructor that the context refutes, such
as ``Z`` after a match on a ``VCons`` of type ``Vec n a``. Branches can have
guards. GHC rejects Template Haskell quotations in dependent ``case``
expressions.

Calls to ``foreach`` functions accept constructor arguments with fields
(including ``S n``, ``S (S n)``, and indexed or existential GADT constructors),
annotated expressions, local variables, immediate single-binder beta redexes,
and checked source calls without forcing ``n`` at type-checking time. Partial
applications such as ``appendNative @Int (S n)`` preserve index relationships
across remaining arguments. When the rest of the type mentions the
``foreach`` binder, a type synonym without parameters whose expansion contains
only promoted constructors, such as ``type One = S Z``, is also a valid
argument: ``replicateNative One True`` means ``replicateNative (S Z) True``.

Function parameters and ``case``-bound variables used in types act as rigid
term skolems unless pattern matching refines them. Global type-family equations
normalize beneath ``foreach`` binders at nominal and representational roles
without evaluating runtime indices or performing function eta-conversion::

    nativeId :: foreach (n :: Nat) -> Vec Int n -> Vec Int n
    nativeId _ xs = xs

    leftUnit :: foreach (n :: Nat) -> Vec Int (Add Z n) -> Vec Int n
    leftUnit = nativeId

Dependent sums (``some``) and erased existentials (``exists``)
--------------------------------------------------------------

A dependent sum (``some``) stores its first component at runtime, and the type
of its second component can depend on that first value. An erased existential
(``exists``) hides a witness type chosen by the producer without storing a type
representation at runtime::

    {-# LANGUAGE DependentTypes #-}
    module Filter where
    import GHC.Sigma (Sigma(Pair))

    data Nat = Z | S Nat
    data Vec a (n :: Nat) where
      Nil  :: Vec a Z
      Cons :: a -> Vec a n -> Vec a (S n)

    type Filtered a = exists (n :: Nat). Vec a n

    filterVec :: (a -> Bool) -> Vec a n -> Filtered a
    filterVec _ Nil = Nil
    filterVec p (Cons x xs)
      | p x       = Cons x (filterVec p xs)
      | otherwise = filterVec p xs

    forgetLength :: (some (n :: Nat) | Vec a n) -> Filtered a
    forgetLength (Pair _ xs) = xs

Both ``exists`` (enabled by :extension:`ExistentialTypes` or
:extension:`DependentTypes`) and ``some`` accept multi-binder telescopes,
shared-type binder groups, and dot or bar delimiters:

- ``exists (m n :: Nat). Pair2 (Vec a m) (Vec a n)`` and
  ``exists {k} (x :: k). Proxy x`` open and pack existential packages implicitly
  through subsumption, preserving lazy evaluation of the payload.
- ``exists (m n :: Nat) | Pair2 (Vec a m) (Vec a n)`` uses explicit ``Pack``
  construction and pattern matching from ``GHC.Exists``. A value without
  ``Pack`` at a bar-delimited existential is an ordinary type mismatch
  (``GHC-83865``). An invalid use of ``Pack``, for example without an explicit
  existential type, reports ``GHC-27432``.
- ``Pack @w payload`` supplies or binds an explicit witness type ``w`` in
  expressions and patterns (including ``Pack @_ payload``) for both the bar
  form and the dot form::

      {-# LANGUAGE DependentTypes #-}
      import Data.Tuple.Experimental (Tuple2)
      import GHC.Exists

      showPacked :: (exists a | Tuple2 a (a -> String)) -> String
      showPacked (Pack @a (x, render)) = render (x :: a)

      packedInt :: exists a | Tuple2 a (a -> String)
      packedInt = Pack @Int (42, show)

- ``GHC.Exists`` (`GHC Proposal #473`_) exports ``Exists``
  (``type Exists p = exists x | p x``), ``Pack``, ``(/\)`` (constructor
  ``MkCPair``, ``infixr 2 /\``), ``discardEvidence :: (c /\ a) -> a``,
  ``withEvidence :: (c /\ a) -> (c => a -> r) -> r``, ``Witness(Witness)`` for
  erased witness tokens, ``withExists``, ``mapExists``, and ``uncurryExists``.
- Checking an expression against ``c /\ t`` emits the constraint ``c``,
  checks the expression against ``t``, and packs the dictionary with
  ``MkCPair``. This also works below an implicit existential, as in
  ``toVec :: List a -> exists n. KnownNat n /\ Vec n a``. A value that already
  has a ``/\`` type passes through unchanged. GHC lazily opens an inferred
  ``c /\ t`` and brings ``c`` into scope across applications, tuples, lists,
  ``if`` conditions, ``case`` scrutinees and patterns, singleton non-recursive
  ``let`` right-hand sides, function equations, and lambdas without forcing
  unused parameters. For example, ``let Render (x, render) = packaged in render x``
  opens a package using a constructor and a nested boxed tuple.
  Lazy bindings support ordinary list patterns and prefix, infix and
  record constructor patterns. A pattern can fail. For example::

      render :: (exists a. Show a /\ Maybe a) -> String
      render p = let Just x = p in show x

  The package supplies the ``Show a`` dictionary. The lazy binding checks
  for ``Just`` when the body demands ``x``. If the payload is ``Nothing``, this
  demand raises a pattern-match exception. Extracting equality evidence
  can force the package without forcing the payload. The witness stays
  within the ``let``. A lazy pattern cannot bind a constructor's own
  existential variables or constraints. Use ``withEvidence``,
  ``discardEvidence``, or a match on ``MkCPair`` for explicit unpacking.
- A binding without a signature can infer a function type whose result is an
  implicit existential. For example, ``f xs = fromList xs`` infers
  ``f :: forall a. List a -> exists n. Vec n a`` when
  ``fromList :: List a -> exists n. Vec n a``.
- A pattern synonym type cannot have an existential result type
  (``GHC-61428``). An argument of existential type is allowed.
- ``some (m n :: Nat) | Pair2 (Vec a m) (Vec a n)`` and
  ``some (m n :: Nat). Pair2 (Vec a m) (Vec a n)`` desugar right-associatively
  to nested ``GHC.Sigma.Sigma`` pairs in any type position.
- ``GHC.Sigma`` exports ``Sigma(Pair)``, ``first :: Sigma a p -> a`` with its
  body (``first (..)``),
  ``second :: foreach (p :: Sigma a b) -> b (first p)``, and
  ``withSigma :: Sigma a p -> (foreach (x :: a) -> p x -> r) -> r``.
- With :extension:`OverloadedRecordDot` (`GHC Proposal #282`), dot projection
  ``r.field`` resolves dependent record selectors and ``GHC.Sigma`` projections
  (``pkg.first`` and ``pkg.second``) by substituting ``r`` into dependent field
  result types. As for a record field, the projection needs its function in
  scope: import ``first`` and ``second`` from ``GHC.Sigma`` to write
  ``pkg.first`` and ``pkg.second``. Nested projections such as
  ``b.inner.letters`` work when GHC can resolve each selector and the
  referenced selectors are in scope. You can also bind a named intermediate
  receiver, as in ``let i = b.inner in i.letters``. Dependent record update
  checks interrelated fields together.
- A retained constructor can unpack a strict product payload whose type
  refers to an earlier retained field. The product's own field types can
  also refer to the index. For example,
  unpacking ``Payload n`` from ``data Payload n = Payload (Field n) Int``
  gives the worker a field of type ``Field n``. An imported pattern match
  uses its local binder for ``n`` when it reconstructs the payload.
  For example, ``{-# UNPACK #-} !(CountedPayload n)`` can store the ``Int#``
  field of ``data CountedPayload (n :: Nat) = CountedPayload {-# UNPACK #-} !Int``
  when optimisations are enabled. In a positional constructor, an unpacked
  payload may precede an erased binder and equality, or use a type variable
  bound by an earlier ``forall``. The retained ``n`` stays boxed.
  :extension:`StrictData` makes a retained field strict where strict fields
  are supported. With optimisation and :ghc-flag:`-funbox-strict-fields`,
  GHC can unpack an independent witness such as
  ``Pack :: foreach (n :: Int) -> Pack``. This requires a positional
  constructor with no result equalities or post-field telescope and no field
  type or multiplicity that mentions the witness. A pattern match rebuilds the
  boxed witness when its body uses it. Writing ``!`` or ``UNPACK`` in a
  ``foreach`` binder domain gives ``GHC-18932``.
- A strict field of type ``a :~: b`` can unpack to nominal equality evidence.
  A field of type ``Coercion a b`` can unpack to its ``Coercible a b`` dictionary.
  An imported constructor pattern can use the equality to refine its result.

Limits of the draft proposals
-----------------------------

:extension:`ExistentialTypes` and :extension:`ExtendedLet` follow the current
text of the unaccepted draft proposals #473 (pull request head
``72de21d16a``) and #523 (pull request head ``f7861dfa72``). Their design can
change. GHC does not yet implement these parts of draft #473:

- Full draft-#473 ``IGiven`` scoping for ``c /\ t`` everywhere in an enclosing
  lambda or ``case``, and the draft's rule that rejects a constraint that two
  such assumptions can solve. Use ``withEvidence``, ``discardEvidence``, or a
  match on ``MkCPair`` when implicit opening does not apply.
- ``Witness`` as a type-level function of an expression. This needs
  expressions in types. ``GHC.Exists.Witness`` is a different type: an erased
  witness token.
- An existential whose body has an unlifted kind ``TYPE rep``. The body of
  ``exists`` must have kind ``Type``. This needs a change to the Core type of
  existentials and a strict opening of a package.
- Substitution of let-bound variables in the type of a ``let`` expression
  (rule Let). For example, ``(let x = mk True in snd x) (fst (mk True))`` is
  rejected, because the two packages do not share a witness. This also needs
  expressions in types.
- The ``@Pack`` form in expressions and patterns, and ``(/\#)``. Write
  ``Pack @w`` to give a witness.

Term promotion, large eliminations, and compile-time evaluation
---------------------------------------------------------------

Under :extension:`DependentTypes`, :ghc-flag:`-fwrite-source-equations` is
enabled by default. GHC stages top-level datatypes, type families, and value
bindings in dependency order. A type can use a function whose definition
follows it in the same declaration group. A top-level declaration splice
ends the group, so earlier declarations cannot use functions from a later
group. Importing modules can use equations from ``.hi`` interfaces, including
when you build the provider with :ghc-flag:`-fno-code` and
:ghc-flag:`-fwrite-interface`.

Promoted conditionals, sections, and lambda-case
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

With :extension:`DependentTypes`, an ``if`` expression, an operator section,
or a lambda-case can occur in a type synonym or type signature::

    {-# LANGUAGE DependentTypes, LambdaCase, NoListTuplePuns #-}
    import Data.Type.Equality ((:~:)(Refl))

    type Choose (flag :: Bool) = if flag then Int else Char
    type Prepend = (True :) [False]
    type Negate (flag :: Bool) = (\case { True -> False; False -> True }) flag

    check :: Negate False :~: True
    check = Refl

An ordinary type-level conditional checks its condition at kind ``Bool``
and selects a branch as a type-level ``case`` does. With
:extension:`RebindableSyntax`, it instead applies the in-scope
``ifThenElse``. A rebound function needs equations that GHC can use in
its type-level evaluation context.

A left section ``(x op)`` and a right section ``(op x)`` use the fixity
and scope of ``op``. They behave as ``\y -> x op y`` and ``\y -> y op x``.
The ordinary restrictions on type lambdas and on using functions in types
also apply to the generated expression.

Enable :extension:`LambdaCase` to write ``\case`` or ``\cases`` in a type.
For ``\cases``, each alternative must contain the same positive number of
patterns. The type-level patterns follow the rules for type-level ``case``.
Matching checks alternatives in source order and columns from left to right.
A required match on an unknown argument can leave the expression unreduced.

A Template Haskell type quotation can represent these constructs with their
expanded forms. For example, an ordinary quoted ``if`` produces a type
case. Splicing or reifying a checked declaration can produce equivalent
syntax with a different spelling. Exact printing of parsed source uses
the original tokens.

Promoted finite ranges and list comprehensions
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Use ``[a .. b]`` and ``[a, b .. c]`` for finite enumerations in types.
They use ``enumFromTo`` and ``enumFromThenTo`` at the element kind,
subject to the usual restrictions on calls in types.

A list comprehension can use generators and Boolean guards. A generator
visits its elements in input order. If a constructor pattern fails, that
element contributes no result. Later qualifiers can refer to variables
bound by earlier generators, and the result can refer to enclosing type
variables. For example::

    {-# LANGUAGE DependentTypes, NoListTuplePuns #-}
    import Data.Type.Equality ((:~:)(Refl))

    type Selected = [b | b <- [False .. True], b]

    onlyTrue :: Selected :~: [True]
    onlyTrue = Refl

:extension:`NoListTuplePuns` lets this example write the promoted list on
the right of the equality as ``[True]``.

GHC translates each type-level generator to an internal closed type family
that applies the qualifier body to each element and appends the results.
The comprehension needs only the public syntax shown here. At term level,
the same example computes ``concatMap keepTrue [False .. True]``, where
``keepTrue True = [True]`` and ``keepTrue False = []``.

A guard whose value is unknown can leave a type-level comprehension
unreduced. A nested generator may require :extension:`UndecidableInstances`
when its translation passes a type lambda to a type-family application in
another type lambda.

Other forms of term promotion
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

A term function whose result type is ``Type`` (from ``Data.Kind``) defines a
large elimination without a separate ``type family`` declaration::

    {-# LANGUAGE DependentTypes #-}
    module LargeElim where
    import Data.Kind (Type)

    data Val = Bot | Arr Val Val

    valPred :: Val -> Type
    valPred Bot       = type ()
    valPred (Arr a b) = type (valPred a -> valPred b)

    defaultVal :: foreach (v :: Val) -> valPred v
    defaultVal Bot       = ()
    defaultVal (Arr _ b) = \_ -> defaultVal b

Each equation right-hand side can write its result type with the ``type``
herald to make the type interpretation explicit (plain type constructors such
as ``Bool`` also work without ``type``).
GHC synthesizes a promoted closed type family for type-level calls such as
``valPred v``. Multi-argument functions (``Val -> Val -> Type``), polymorphic
list eliminations (``forall a. [a] -> Type``), and functions mutually recursive
with datatypes follow the same rule. A recursive group can contain several
such functions and datatypes. For this case, give each function a complete
type signature and each type a standalone kind signature. Use ordinary
arrows ending in ``Type`` and unguarded pattern equations for these functions.
GHC must be able to check the signatures and declaration headers before
it checks the equations. The bodies of the type declarations can use
the functions. The equations of one function cannot call another
function in the same recursive group.

The domain can be an indexed datatype. A constructor can fix an index,
as ``KZ :: KA Z``, or have an existential, as ``VC :: Bool -> V n -> V (S n)``.
The domain can also have a closed index, as ``RU Z``. For example, with
``fixed :: forall (n :: Nat). KA n -> Type``, ``fixed KZ = Int`` and
``fixed KS = Bool``, the type ``fixed KZ`` reduces to ``Int``. A recursive
call can be at another index, as ``bigV (VC _ v) = Maybe (bigV v)``.

The equations can end with a catch-all
row, such as ``g _ = Bool``. The first matching equation applies, so a call on
a rigid argument stays unreduced until an earlier equation cannot match. Over
an indexed datatype, a catch-all row applies only to a constructor. For
example, with ``g KZ = Int`` and ``g _ = Bool``, the type ``g k`` for a rigid
``k :: KA (S Z)`` stays unreduced, and ``g KS`` reduces to ``Bool``. A
definition without patterns whose right-hand side is a function or a type
constructor applied to zero or more arguments is eta-expanded. For example, ``g :: Val -> Type`` with
``g = valPred`` behaves like ``g v = valPred v``, and ``f :: Nat -> Type``
with ``f = Fin`` behaves like ``f n = Fin n``.

A partial call at an unmatchable arrow kind is eta-expanded. For example, with
``idAt :: forall (b :: Nat %U -> Type). b Zero -> b Zero``, the argument of
``idAt @(const (Fin One))`` is checked as ``\x -> const (Fin One) x``. At a
matchable arrow kind, a partial call of a function without checked equations
is still rejected.

The parameters of a promoted function have unmatchable arrow kinds. When the
function has checked equations, GHC also accepts a type constructor or a
promoted data constructor at such a parameter and eta-expands it. For example,
with ``compM :: (Nat -> Type) -> (Nat -> Nat) -> Nat -> Type`` and
``compM f g x = f (g x)``, the type ``compM Fin Succ Zero`` reduces to
``Fin (Succ Zero)``. A call that GHC evaluates without checked equations gets
the same conversion. Its function-valued operands stay opaque during the
evaluation, and the result applies them. For example, with
``applyN :: (Nat -> Nat) -> Nat -> Nat`` and ``applyN f n = f n``, the type
``applyN Succ Zero`` reduces to ``Succ Zero``, and ``flip f2 Zero Zero`` reduces
to the call ``f2 Zero Zero``.

The export list of a function decides whether importers can reduce calls of
it in types (see *Exporting function bodies* below). When a module has no
export list, or writes ``module LargeElim (Val, valPred (..)) where`` with an
explicit body export ``valPred (..)``, importers reduce ``valPred`` calls,
also when the module exports ``Val`` without its constructors, or when an
equation names a type that the module does not export. A plain export item
``valPred`` in an explicit export list withholds its equations. The same holds
for functions that return values, such as a lookup over an indexed type.
Checked equations can refer to private local functions, whereas a plain export
item for a local callee withholds its equations.

Nonrecursive local ``let`` and ``where`` bindings in the static subset unfold
their definitions in dependent types while keeping lazy runtime sharing. This
includes checked arithmetic, constructors, and unary function compositions.
A composition can have one function, as in ``k y = s y`` or ``k = succN``. A
local function whose body applies a data constructor, such as
``h x = Succ x``, stays opaque::

    prefixed :: foreach (rows :: Nat) (cols :: Nat) -> Vec Bool (1 + rows * cols)
    prefixed rows cols =
        let cells = rows * cols
        in replicateNative (1 + cells) True

    packIso :: forall a b c.
               foreach (f :: a -> b) (g :: b -> a)
                       (h :: b -> c) (k :: c -> b)
            -> (foreach (x :: a) -> g (k (h (f x))) :~: x)
            -> (foreach (y :: c) -> h (f (g (k y))) :~: y)
            -> Iso a c
    packIso f g h k left right = MkIso @a @c to from left right
      where
        to x = h (f x)
        from = g . k

Recursive local functions and effectful bindings remain opaque term skolems.

When a closed lifted Peano datatype defines a ground ``Num`` instance with a
certified three-guard ``fromInteger`` method (guarding ``n < 0``, returning the
zero constructor at ``n == 0``, and applying the successor constructor to
``fromInteger (n - 1)``), GHC promotes nonnegative type-level numerals at that
kind directly without requiring a separate ``FromNatural`` instance::

    three   :: Vec Bool 3
    three = replicateNative 3 True

    oneMore :: foreach (n :: Nat) -> Vec Bool (n + 1)
    oneMore n = replicateNative (n + 1) True

A library can define equations for the ``FromNatural`` type family from
``GHC.TypeNats.Experimental`` in ``ghc-experimental``. For a nonnegative
numeral at a known user-defined kind, GHC uses a matching equation before it
tries to evaluate the ``Num`` method. The integer token ``-0`` has value zero
and follows this rule.

At the expected kind ``Int``, a numeral in a type is the promoted ``'I# n#``.
A retained argument at an ``Int`` domain can be a numeral with the same
index. Both can use negative integer literal tokens with
:extension:`NegativeLiterals` or :extension:`LexicalNegation`. Bounded
``Int`` and ``Word`` literals convert to the target platform's word width
(wrapping modulo ``2^width``). Source numerals that wrap to the same target
value denote the same promoted index. Distinct target values are apart.
GHC Proposal #378 (section 4.9) needs this::

    data X (a :: Int) (b :: Int) = X

    data T where
      MkT :: forall (a :: Int) -> foreach (b :: Int) -> X a b -> T

    ex7 :: T -> Int
    ex7 (MkT a b x) = b          -- ex7 (MkT 1 2 X) == 2

    three :: (3 :: Int) :~: 3
    three = Refl

Where the kind is not known yet, as in ``Proxy :: Proxy 3``, the numeral
has kind ``Natural``. Write ``Proxy (3 :: Int)`` there.

When :extension:`RebindableSyntax` is off, a literal whose integer value is
less than zero can use ``fromInteger`` on the signed ``Integer``. To
evaluate the call at a known user-defined kind, GHC needs a uniquely
selected ground ``Num`` instance with no dictionary arguments. The method
must be available for closed evaluation, and its result constructors must
be in scope. This requires a target interpreter and follows the rules for
closed calls in types.

A retained signature can use its bound ``Num`` dictionary to form a negative
literal index. The result index of ``scopedNegative`` uses the same
dictionary and signed operand as the call in its definition::

    {-# LANGUAGE AllowAmbiguousTypes, DependentTypes, NegativeLiterals #-}
    import Data.Proxy (Proxy(..))

    scopedNegative :: forall a. Num a
                   => foreach (_x :: Bool) -> Proxy (-3 :: a)
    scopedNegative _ = scopedFromInteger @a (-3 :: Integer)

    scopedFromInteger :: forall a. Num a
                      => foreach (n :: Integer) -> Proxy (fromInteger @a n)
    scopedFromInteger _ = Proxy

An ordinary signature can also use a negative literal at an abstract kind
with a ``Num`` constraint::

    negative :: forall a. Num a => Proxy (-3 :: a)
    negative = Proxy

    negativeInt :: Proxy (-3 :: Int)
    negativeInt = negative @Int

In this ordinary signature, specialization at ``Int``, ``Word``, ``Integer``,
``Float``, or ``Double`` reduces the literal. Specialization at ``Natural``
or a user-defined kind leaves the literal unreduced. An unconstrained
negative numeral and a negative literal written at kind ``Natural`` are
errors.

At a list kind, such as ``String``, a string literal in a type is the promoted
list of its characters, as at the term level::

    type S :: String
    type S = "ab"                -- S = ['a', 'b']

    rev :: reverse "abc" :~: "cba"
    rev = Refl

At the kind ``Symbol``, and where the kind is not known yet, a string literal
has kind ``Symbol``, as before.

With :extension:`OverloadedStrings`, a closed call can use a string literal
at a known argument kind. GHC selects the ordinary ``IsString`` instance
for that kind and reads back the result of the complete call. For example,
with ``import Data.Text (Text, pack, unpack (..))``::

    contents :: unpack "λ" :~: ("λ" :: String)
    contents = Refl

The call uses ``IsString Text`` and produces a result at kind ``String``.
GHC can also use a ground ``IsString`` instance for a standalone literal.
When the result has a supported representation, GHC evaluates
``fromString`` and reads back the result. Otherwise GHC can use an opaque
application of the worker identified by the imported dictionary.
For example, the ``Text`` instance uses ``pack``::

    textIndex :: Proxy ("hello" :: Text)
    textIndex = Proxy

    matchesPack :: pack "hello" :~: ("hello" :: Text)
    matchesPack = Refl

An opaque application keeps the representation of ``Text`` abstract.
If two different inputs produce the same text, opaque applications alone
give no proof of that equality. These conversions require the standard
string syntax.

When open evaluation returns a ``Char`` literal, GHC reads it back as the
same type-level literal. For example, a function exported with its body as
``mark (..)`` and defined as ``mark _ = 'x'`` at type ``Bool -> Char`` lets
a client prove ``mark b :~: 'x'`` for a rigid ``b :: Bool``. The evaluator
can read this result without inspecting ``b``. GHC also records a checked
equation for a boxed pair that returns a copied argument and a ``Char``
literal in either order. For example, export ``tag (..)`` and define
``tag b = (b, 'x')`` at type ``Bool -> (Bool, Char)``. A client that imports
``tag (..)`` can prove ``tag b :~: '(b, 'x')`` without an interface unfolding.

Open calls can also return primitive literals at kinds ``Int#``, ``Word#``,
``Char#``, ``Float#``, and ``Double#``. For example, a function exported with
its body as ``mark# (..)`` and defined as ``mark# _ = 'x'#`` at type
``Bool -> Char#`` lets a client pass ``mark# b`` to a type family that
matches on ``'x'#``. Readback keeps the sign bit of floating-point zero,
so ``-0.0##`` and ``0.0##`` are distinct type literals. Open evaluation
can also observe a boxed ``Float`` or ``Double`` when its primitive field
evaluates to a literal. The checked equation for a boxed pair can also
record a literal such as ``1.5`` alongside a copied argument when
desugaring produces ``F# 1.5#`` or ``D# 1.5##``. When desugaring produces a
call to ``negate`` for ``-0.0``, the checked pair equation leaves that field
opaque. Use ``D# (-0.0##)`` to record the negative zero as a literal.
Fixed-width primitive types such as ``Int8#`` and ``Word64#`` can occur as
kinds. Their sized literal syntax remains available only in terms.

With :extension:`DependentTypes`, closed type families can infer unlifted
kinds for their parameters and results from their equations. For example,
with :extension:`UnboxedTuples`::

    type family First x where
      First (# a, b #) = a

The parameter accepts unboxed tuple types. Each component representation
defaults to lifted when the equations leave it unconstrained.

With both :extension:`DependentTypes` and :extension:`UnboxedSums`, types also
accept the expression syntax for an unboxed sum with one selected arm (GHC
Proposals #378 and #475 do not specify a selected-arm spelling in types). For
example::

    type family IsLeft (value :: (# Bool | Bool #)) :: Bool where
      IsLeft (# b | #) = b
      IsLeft (# | b #) = False

The two patterns have the kind ``(# Bool | Bool #)``. Add more bars to
select an arm of a larger sum, as in ``(# | True | #)`` for the middle
arm of a three-arm sum.

GHC also evaluates closed ground calls to ordinary functions at compile time
during type checking::

    {-# LANGUAGE DependentTypes, ListTuplePuns #-}
    import qualified Data.Char
    import Data.Type.Equality ((:~:)(Refl))

    upper :: Data.Char.toUpper 'x' :~: 'X'
    upper = Refl

    total :: Prelude.sum '[2, 3, 5] :~: 10
    total = Refl

    evenSum :: Prelude.odd (Prelude.sum '[2, 3, 5]) :~: 'False
    evenSum = Refl

A closed call of ``Data.Char.toUpper``, ``toLower``, ``isDigit`` or ``isSpace``
reduces, as in ``toUpper 'x' :~: 'X'``. ``base`` publishes no checked equations
for these functions. So an open call does not reduce. For example,
``(toUpper c ~ uc, KnownChar uc)`` has no ``KnownChar`` instance for a known
``c`` that arrives later, and an open call with a Given reports GHC-05617.
Safe Haskell rejects closed bytecode execution during type checking.

A call that GHC cannot reduce stays an opaque type that is equal only to
itself (GHC Proposal #378). This applies to a function without checked
equations, such as a partial or divergent function or a ``SOURCE`` import, to
a call that fails or exceeds the evaluation limit, and to a call that is stuck
on a rigid argument. For example, ``Proxy (loop Zero)`` is a valid type for a
divergent ``loop``. But ``pm Zero :~: Int`` has no proof for a partial ``pm``
with ``pm Zero = Int``, because the call ``pm Zero`` stays opaque.

When GHC attempts to run a closed call during type checking, it needs an
interpreter for the target. For a cross-compiler, configure a compatible
external interpreter and its target libraries; this prerequisite also applies
under :ghc-flag:`-fno-code`. Quotations, splices,
:extension:`ExplicitLevelImports`, ``hs-boot`` files, and Backpack signatures
disable closed execution. When closed execution is unavailable or fails, an
ordinary call site falls back to an opaque head, so a subsequent type mismatch
can report a failed equality rather than an interpreter diagnostic. Checked
equations reduce in the type checker without this interpreter prerequisite.

A closed call runs the code of the module that defines the function. So in
``ghc --make``, GHC builds byte code for the home modules that a module with
:extension:`DependentTypes` imports before it checks that module, as it does
for :extension:`TemplateHaskell` with :ghc-flag:`-fprefer-byte-code`. When
GHC writes object files, it also writes the byte code of those modules to
``.gbc`` files next to their object files (or in :ghc-flag:`-gbcdir ⟨dir⟩`),
as with :ghc-flag:`-fbyte-code-and-object-code`, so a later build does not
compile them again. Under :ghc-flag:`-fno-code`, GHC writes no object files
for them. With :ghc-flag:`-fno-code` and :ghc-flag:`-fwrite-interface`, it
writes their ``.gbc`` files in the same places, so a later build does not
compile them again either. Without :ghc-flag:`-fwrite-interface`, it writes
no files for them.

When rewrite rules are enabled (:ghc-flag:`-fenable-rewrite-rules`, implied by
``-O``), a rule can change the result of a call. GHC then uses the checked
equation of an imported function only when it can check the active rules for
that function. Otherwise it reports ``GHC-83605``. A function of type
``forall a. a -> a`` with no rules, such as ``Prelude.id``, gives the same
result at every optimisation level.

A rewrite rule can make the optimised program compute a different value than
the closed call. So with :ghc-flag:`-fenable-rewrite-rules` (implied by
:ghc-flag:`-O`), GHC rejects a closed call with ``GHC-83605`` when a function
that the call or its unfoldings reach has an active ``RULES`` pragma. GHC
ignores built-in rules, rules that GHC generates (for example from
``SPECIALISE`` pragmas), rules that are never active, and rules from the
libraries that come with GHC, such as ``base``, ``containers`` and ``text``.
The interface of a function records the functions that its closed calls
reach. A module that uses the function checks them against its own rules, so
an orphan rule that only an importer sees also makes GHC reject the use. GHC
does not record functions of the libraries that come with GHC, so an
importer's orphan rule on such a function is not checked.

Exporting function bodies
~~~~~~~~~~~~~~~~~~~~~~~~~

An export list controls which function bodies other modules can use in types
(Eisenberg's thesis, section 4.4.6). An item ``f`` exports the name and the
type of ``f``. An item ``f (..)`` also exports the body of ``f``::

    {-# LANGUAGE DependentTypes #-}
    module Prev (Nat (..), prev (..), half) where

    data Nat = Zero | Succ Nat

    prev :: Nat -> Nat
    prev Zero     = Zero
    prev (Succ n) = n

    half :: Nat -> Nat
    half Zero            = Zero
    half (Succ Zero)     = Zero
    half (Succ (Succ n)) = Succ (half n)

An importer of ``Prev`` reduces ``prev (Succ n)`` to ``n``. A call of ``half``
in a type of an importer does not reduce. It is equal only to itself, so
``half n`` in the types of ``Prev`` and ``half n`` in the types of the
importer are the same type. Inside ``Prev``, ``half`` reduces as usual.

- A module without an export list exports all bodies. The item ``module M``
  for the current module ``M`` also exports the bodies of its functions.
- Only a module that enables :extension:`DependentTypes` can write
  ``f (..)`` for a function. In other modules, the export list does not
  control function bodies.
- The defining module decides. An import list or a re-export accepts
  ``f (..)``, but it cannot remove a body that the defining module exports.
  This deviates from the import side of the thesis rule. One interface
  serves all importers, and Idris 2 (``export`` and ``public export``) and
  Lean 4 (``@[expose]``) also control bodies only where a function is
  defined. Instead, :ghc-flag:`-Wmissing-body-imports` warns when a module
  uses the body of a function that it imports without ``(..)``.
  ``docs/dependent-haskell/IMPLEMENTATION-NOTES.md`` (entries B1 to B5) in the GHC
  source tree gives the reasons for these rules.
- A function that the module does not export keeps its body. An exported
  body that calls it can reduce in importers.
- The rule also applies to a function without certified equations. An
  importer does not run the code of such a function in a type, and does not
  read its unfolding, unless the defining module exports it with ``(..)``.

.. ghc-flag:: -Wexported-body-uses-withheld
    :shortdesc: warn when an exported function body uses a function whose body is not exported
    :type: dynamic
    :reverse: -Wno-exported-body-uses-withheld
    :category: warnings

    :default: on
    :since: 10.2

    In a module that enables :extension:`DependentTypes` and has an export
    list, warn when an exported body uses a function whose body is not
    exported. An exported body is the body of an item ``f (..)``, of a
    function that the module does not export, or of an instance method. The
    function whose body is not exported is a local function that the export
    list exports as ``g`` without ``(..)``, or an imported function whose
    defining module exports it without ``(..)``. Importers cannot reduce a
    call of ``f`` past the call of ``g``. Export ``g (..)`` to export its
    body. Use ``-Werror=exported-body-uses-withheld`` to reject such
    definitions, as Idris 2 does.

.. ghc-flag:: -Wmissing-body-imports
    :shortdesc: warn when a module uses the body of a function that it imports without ``(..)``
    :type: dynamic
    :reverse: -Wno-missing-body-imports
    :category: warnings

    :default: on
    :since: 10.2

    In a module that enables :extension:`DependentTypes`, warn when the module
    imports ``f`` by an import item without ``(..)``, and a type that the
    module writes uses the body of ``f``: a call of ``f`` reduces by the
    equations of ``f``, or a closed call runs the code of ``f``. The body is
    available all the same. Import ``f (..)`` to say that the module uses it.
    A use of ``f`` inside the reduction of another function does not count.
    Use ``-Werror=missing-body-imports`` to get the import rule of Eisenberg's
    thesis.

.. ghc-flag:: -Wimplicit-function-quantification
    :shortdesc: warn when a signature implicitly quantifies a variable whose kind is a function to a value kind
    :type: dynamic
    :reverse: -Wno-implicit-function-quantification
    :category: warnings

    :default: on
    :since: 10.2

    In a module that enables :extension:`DependentTypes`, warn when a
    signature without an explicit ``forall`` implicitly quantifies a type
    variable whose kind is a function kind with a value result kind, such as
    ``N -> N`` or ``Nat -> Nat -> Nat``, and applies it. Such a variable
    usually stands for a function that the module does not import::

        claim :: P (double Z) -> P (double Z)   -- 'double' is not imported

    Here ``double`` is a type variable, and the signature says nothing about
    the function ``double``. Import the function, or quantify the variable
    with an explicit ``forall``. The warning does not fire for variables whose
    result kind is ``Type``, ``Constraint`` or a kind variable, such as ``m``
    in ``m a``.

Termination of functions in types
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. pragma:: TERMINATING ⟨name⟩

    :where: top-level

    Assert that the top-level function ⟨name⟩ terminates, so that GHC uses
    its equations in types although it cannot prove termination.

GHC uses the equations of a function in types only when it can prove that the
recursion terminates. The proof is size-change termination: each recursive call
must make an argument structurally smaller. A function without a proof keeps
its runtime meaning, but a call of it in a type does not reduce. It is equal
only to itself, as a ``partial def`` in Lean 4.

The pragma ``{-# TERMINATING f #-}`` asserts that ``f`` terminates, as the
pragma of the same name does in Agda. GHC then uses the equations of ``f``
in types without the termination check::

    {-# LANGUAGE DependentTypes #-}
    module Log where

    data Nat = Zero | Succ Nat

    half :: Nat -> Nat
    half Zero            = Zero
    half (Succ Zero)     = Zero
    half (Succ (Succ n)) = Succ (half n)

    {-# TERMINATING log2 #-}
    log2 :: Nat -> Nat
    log2 Zero     = Zero
    log2 (Succ n) = Succ (log2 (half n))

The argument ``half n`` is not a subterm of ``Succ n``, so without the pragma
``log2 (Succ (Succ (Succ (Succ Zero))))`` does not reduce in a type. With the
pragma, it reduces to ``Succ (Succ Zero)``.

- If the assertion is false, reduction in a type stops at the reduction-depth
  limit (``-freduction-depth``) with an error. GHC does not hang.
- The pragma changes only the termination check. A function outside the
  fragment that GHC can compile to equations still does not reduce.
- For mutually recursive functions, each function needs the pragma.
- In :ghc-flag:`-ddump-totality`, an asserted function with no other totality
  failure and its callers are reported as ``total assuming TERMINATING``,
  listing the assumed functions transitively. :ghc-flag:`-Wnon-total-bindings`
  and :ghc-flag:`-Wnon-total` accept them, while
  :ghc-flag:`-Wterminating-pragmas` flags each use, also when the check could
  prove the function total. A binding annotated with ``{-# TOTAL f #-}``
  rejects any direct or transitive ``TERMINATING`` dependency as a compile
  error.
- The pragma is allowed under :extension:`Safe`. Its equations do not overlap,
  so a false assertion can make type checking fail, but it cannot make it
  unsound.
- The pragma also applies to a function over a scope-indexed data type, such
  as the evaluator of a typed lambda calculus. There, a case on the result of
  a recursive call can call the function again::

      {-# TERMINATING eval #-}
      eval :: Expr [] ty -> Val ty
      eval (Lam body)  = LamVal body
      eval (App e1 e2) = case eval e1 of
        LamVal body -> eval (substE LZ e2 body)
      eval TT          = TTVal

  Mutually recursive functions over such types, such as a separate ``apply``,
  work when each function has the pragma.
- Without :extension:`DependentTypes`, GHC does not know the pragma. It warns
  under :ghc-flag:`-Wunrecognised-pragmas` and ignores it.

Type-level ``let``, ``case``, lambdas, and the ``data`` herald
--------------------------------------------------------------

Type definitions and signatures can bind intermediate types with ``let``,
branch on constructors or ground types with ``case``, and write higher-order
type lambdas::

    {-# LANGUAGE DependentTypes, TypeFamilies #-}
    module SurfaceGuide (PairUp, Payload, ByType, WithError, Result) where
    import Data.Kind (Type)
    import Data.Tuple.Experimental (Tuple2)
    import GHC.Matchability (U)

    type PairUp a = let b = Maybe a in Tuple2 b b

    type Payload b = case b of
      True  -> Int
      False -> Bool

    type ByType a = case a of
      Bool     -> Int
      Ordering -> Char

    type WithError :: Type %U -> Type
    type WithError = (\err result -> Either err result) String

    type Result = WithError (Payload 'True)

Here ``Result`` reduces to ``Either String Int``, and ``ByType Bool`` reduces
to ``Int``. With :extension:`DependentTypes` or :extension:`ExtendedLet`
(`GHC Proposal #523`_), term-level ``let`` and ``where`` blocks can also declare
nonrecursive local ``type`` synonyms that reference enclosing ``foreach``
binders::

    headSum :: foreach (n :: Nat) -> Tuple2 Int Int -> Vec Int n -> Int
    headSum n (u, v) tailVec =
      let type PairOf a = Tuple2 a a
          pair :: PairOf Int
          pair = (u, v)
          combined :: LocalVec Int
          combined = VCons (fst pair + snd pair) tailVec
      in case combined of
           VCons total _ -> total
      where
        type LocalVec b = Vec b (S n)

A local synonym can also have a lower-case name if it has no parameters, as in
``let type b = Int in (3 :: b)``. A signature in the same block that mentions
``b`` refers to the synonym and does not quantify ``b``. A top-level
``type b = Int`` is an error.

A type-level ``let`` can bind an upper-case synonym, with or without
parameters, as in ``f :: let F = Int in F -> F`` and
``g :: let Pr a = Tuple2 a a in Pr Int -> Int``. A synonym with parameters is a
type lambda (``let Pr = \a -> Tuple2 a a``), so it follows the rules of type
lambdas.

A type-level ``let`` can also match a promoted value against the sole
constructor of a regular data type and bind its fields. Write this pattern in
parentheses, as in ``let (Grid rows cols) = g in rows + cols``. Without the
parentheses, the same text defines a synonym with parameters, as the draft
proposal specifies.

A ``where`` block of type declarations can follow a signature, a type
synonym, a ``data`` or ``newtype`` declaration with ``=``, and a type
declaration can be among the constructors of a GADT. GHC changes the block
into a type-level ``let`` around the signature body, the synonym right-hand
side, or each constructor field type::

    {-# LANGUAGE DependentTypes #-}
    module WhereDecls where

    f :: Int -> c where
      c = Bool
    f n = n > 0

    data D = MkD b | MkE { field :: b } where
      b = Int

    data G where
      b = Int
      MkG :: b -> G

The declarations can mention the type variables of the declaration. A
declaration in a GADT block must have a lower-case name, and it does not
scope over the result type or the context of a constructor.

Type families under :extension:`DependentTypes` also support promoted primitive
``Char#`` literals (``'C# 'a'#`` under :extension:`MagicHash`), promoted unboxed
tuples ``(# a, b #)`` (under :extension:`UnboxedTuples`), and standalone open
type families with class constraints in their kind signatures (such as
``type ItemOf :: HasItem c => c -> Type``).

Dual to the ``type`` herald (:ref:`explicit-namespaces`), :extension:`ExplicitNamespaces`
(implied by :extension:`DependentTypes`) enables the ``data`` namespace herald
in type syntax, expressions, and patterns (`GHC Proposal #378`_ Section 4.3.4).
Writing ``data t`` resolves names in the data-constructor and term namespaces
first before falling back to the type namespace, and interprets list and tuple
brackets as promoted data constructors even under :extension:`NoListTuplePuns`::

    {-# LANGUAGE DependentTypes #-}
    import Data.Proxy (Proxy(Proxy))

    data Tag = Tag

    -- Proxy Tag selects the type Tag :: Type;
    -- Proxy (data Tag) selects the promoted constructor 'Tag :: Tag.
    tagProxy :: Proxy (data Tag)
    tagProxy = Proxy

    emptyListProxy :: Proxy (data [])
    emptyListProxy = Proxy

    pairProxy :: Proxy (data (True, False))
    pairProxy = Proxy

Inside ``data (...)``, explicit ``:: kind`` and ``@kind`` annotations switch
back to type syntax.

Typed holes, advisory totality, and companion packages
------------------------------------------------------

.. note::

    The extended typed-hole API (``ExprHoleFit``, ``tcCheckExprHoleFit``, and
    ``tcCheckPsExprHoleFit``), opt-in totality and strict-positivity checks
    (:ghc-flag:`-Wnon-total`, :ghc-flag:`-ddump-totality`,
    :ghc-flag:`-fwrite-totality`, ``TOTAL``/``PARTIAL``/``TERMINATING``
    pragmas), verified-total proof erasure (:ghc-flag:`-ferase-total-proofs`),
    ``U:<name>`` ``TcPlugin`` interoperability, and ``typeEvalPlugin`` are
    extensions beyond `GHC Proposal #378`_. They follow the Opt-In Principle:
    modules that do not enable :extension:`DependentTypes` or the relevant
    flags and plugins are unaffected.

Under :extension:`DependentTypes`, typed holes (see :ref:`typed-holes`) inspect
local ``foreach`` runtime indices, local ``let`` and ``where`` bindings, and
GADT equality Givens:

- Built-in valid hole fits check individual in-scope identifiers, polymorphic
  constructors (such as ``Refl``), GADT constructors, and ``foreach`` functions
  at in-scope runtime term indices, including point-free ``foreach`` holes.
- When :ghc-flag:`-frefinement-level-hole-fits=⟨n⟩` is enabled, GHC splits a
  goal into typed subgoals by peeling visible function arrows, ``foreach``
  binders, and required ``forall a ->`` binders (supporting existential
  intermediate variables such as ``trans (_ :: lhs :~: b0) (_ :: b0 :~: rhs)``
  when :ghc-flag:`-fabstract-refinement-hole-fits` is also set).
- When a hole type contains a stuck promoted function application on an unsplit
  local variable, GHC suggests pattern-matching on that variable and lists its
  constructors under ``Suggested fixes``.
- Hole-fit plugins (see :ref:`hole-fit-plugins`) can return verified compound
  expressions via the ``ExprHoleFit`` constructor of ``HoleFit`` and check
  candidate expressions speculatively with ``tcCheckExprHoleFit`` (on
  ``LHsExpr GhcRn``) or ``tcCheckPsExprHoleFit`` (on ``LHsExpr GhcPs``).

Dependent Haskell does not require termination by default. Authors who want
strict positivity or structural termination checks can enable
:ghc-flag:`-Wnon-positive-datatypes`, :ghc-flag:`-Wnon-total-bindings`,
:ghc-flag:`-Wterminating-pragmas`, the warning group :ghc-flag:`-Wnon-total`
(formerly ``-Wtotality``), or the dump flag :ghc-flag:`-ddump-totality`. None
of these flags are enabled by :ghc-flag:`-Wall` or
:extension:`DependentTypes`.

Under :extension:`DependentTypes`, two per-binding pragmas complement
``{-# TERMINATING f #-}``:

- ``{-# TOTAL f #-}`` requires GHC to verify that ``f`` is total without
  relying on any ``TERMINATING`` pragma (directly or transitively). If ``f``
  cannot be verified total or depends on ``TERMINATING``, GHC emits a compile
  error even when :ghc-flag:`-Wnon-total` is off.
- ``{-# PARTIAL f #-}`` marks ``f`` as intentionally partial. It suppresses
  :ghc-flag:`-Wnon-total-bindings` on ``f`` itself while leaving ``f``
  uncertified for type-level reduction and for callers (a binding with
  ``{-# TOTAL g #-}`` that calls ``f`` still fails).

.. ghc-flag:: -Wnon-positive-datatypes
    :shortdesc: Warn on data, newtype and class declarations that are not strictly positive.
    :type: dynamic
    :reverse: -Wno-non-positive-datatypes
    :category: warnings

    :default: off
    :since: 10.2

    Warn when a local ``data``, ``newtype`` or ``class`` declaration contains
    a non-strictly-positive recursive occurrence. A class counts as a record
    of its superclasses and methods, because a dictionary is such a record.
    The check follows mutual recursion, type synonyms, container types (also
    from other modules), and the equations of closed type families, including
    the equations of a large elimination in a retained field. It uses the type
    family instances that the module of the declaration can see. Two kinds of type can stand
    for the datatype itself, so the check treats them as recursive
    occurrences: an application of an open family, or of a closed type
    family without equations; and an existential type variable of a
    constructor, because a GADT index, a constraint or another field can
    make it equal to the datatype. These rules also reject some harmless
    types, such as ``forall b. Show b => MkObj (b -> String) b``.
    If an open family in a method is the only problem of a class, as in
    ``Generic`` and ``IsList``, GHC does not report the class. It checks each
    instance instead, and an instance that does not pass is not total.
    Use ``-Werror=non-positive-datatypes`` to reject non-positive datatypes
    and classes as compile errors.

.. ghc-flag:: -Wnon-total-bindings
    :shortdesc: Warn on top-level bindings not verified as total.
    :type: dynamic
    :reverse: -Wno-non-total-bindings
    :category: warnings

    :default: off
    :since: 10.2

    Warn when a top-level value binding cannot be verified as ``total`` or
    ``total assuming TERMINATING`` (see :ghc-flag:`-ddump-totality`) and does
    not carry a ``{-# PARTIAL f #-}`` pragma. The warning gives the reason, for
    example missing cases, a call of ``error``, recursion that does not
    decrease, a non-positive datatype, or a call of an imported function
    without totality information. Use ``-Werror=non-total-bindings`` to reject
    unverified bindings as compile errors while allowing explicit ``PARTIAL``
    and ``TERMINATING`` annotations.

.. ghc-flag:: -Wterminating-pragmas
    :shortdesc: Warn on top-level bindings that rely on TERMINATING pragmas.
    :type: dynamic
    :reverse: -Wno-terminating-pragmas
    :category: warnings

    :default: off
    :since: 10.2

    Standalone opt-in audit flag (not part of :ghc-flag:`-Wnon-total`). Warn
    when a top-level binding carries a ``TERMINATING`` pragma or relies
    transitively on a ``TERMINATING`` binding (local or imported). Use
    ``-Werror=terminating-pragmas`` to reject ``TERMINATING`` assumptions as
    compile errors.

.. ghc-flag:: -Wnon-total
    :shortdesc: Enable -Wnon-positive-datatypes and -Wnon-total-bindings.
    :type: dynamic
    :reverse: -Wno-non-total
    :category: warnings

    :default: off
    :since: 10.2

    Warning group enabling :ghc-flag:`-Wnon-positive-datatypes` and
    :ghc-flag:`-Wnon-total-bindings`. Pass ``-Werror=non-total`` to turn both
    checks into compile errors while respecting explicit ``PARTIAL`` and
    ``TERMINATING`` pragmas. The former name ``-Wtotality`` is a deprecated
    alias for ``-Wnon-total``.

.. ghc-flag:: -ddump-totality
    :shortdesc: Dump totality classifications for top-level bindings.
    :type: dynamic
    :category: debugging

    :default: off
    :since: 10.2

    Inspect local algebraic datatypes, classes and zonked top-level value
    bindings and dump one classification line per binding (plus any
    non-positive local datatypes and classes) through GHC's standard dump output. The dump is advisory: it
    never fails compilation under :ghc-flag:`-Werror`, and it does not alter
    Core conversion, optimization, or ``.hi`` interface files.

    GHC recomputes the top-level call graph across signed and unsigned bindings
    and checks pattern-match coverage privately without requiring
    :ghc-flag:`-Wincomplete-patterns`. The coverage check also covers record
    updates, and it does not use ``COMPLETE`` pragmas, because GHC does not
    verify them. GHC classifies each binding into one of four categories:

    - ``total`` (or ``total (plugin [p1, ...])``): for total arguments, the
      binding gives a total result. A function argument is total when it gives
      total results for total arguments, so ``apply f x = f x`` is total. The
      built-in check works on the desugared Core of the binding: its matches
      must cover every case, it must not call a function that fails (such as
      ``error``) or use a non-positive datatype or a dictionary of a
      non-positive class, an unsafe primitive operation,
      or a foreign function, and its recursion (including mutual recursion and
      recursion through local helpers) must pass the size-change termination
      test of Lee, Jones and Ben-Amram (POPL 2001). A recursive call decreases
      when an argument is a strict part of a constructor pattern of the caller.
      When a ``totalityCheckPlugin`` certifies an SCC (see
      :ref:`totality-checking-plugins`), the verdict records the plugin's
      provenance label and propagates it transitively to local and cross-module
      callers as ``total (plugin [p1, ...])``.
    - ``total assuming TERMINATING (names)``: GHC verified totality assuming
      the listed ``TERMINATING`` bindings (directly or transitively).
    - ``not total (<reason>)``: the binding is definitely partial because it
      carries a ``PARTIAL`` pragma, unconditionally evaluates to bottom
      (outside a multi-branch case), or was refuted by a
      ``totalityCheckPlugin`` via ``TotalityPluginNotTotal``.
    - ``unknown (<reason>)``: GHC could not verify the binding (and no
      ``totalityCheckPlugin`` certified or refuted it). The reason names the
      first cause, such as ``missing cases: B``, branch-local
      ``calls ‘error’``, ``recursion does not decrease: ‘f’ -> ‘f’``, or
      ``calls ‘g’, which is not total``, and the source position of the
      call when there is one.

    A function that is the head of a ``RULES`` pragma of the module is
    ``unknown``, because GHC does not check that a rule keeps the value of
    a call. GHC trusts the rules that are never active and the rules of its
    boot libraries.

    A call of an imported function uses the verdict that its module
    recorded with :ghc-flag:`-fwrite-totality`. A function of a module
    that recorded no verdicts, or of a ``{-# SOURCE #-}`` import, makes
    the caller ``unknown``. A function whose result is a type is
    ``total`` when GHC certifies its equations for use in types, because
    the certification checks that they terminate. GHC checks instance
    methods like other bindings. A binding that calls a method of an instance
    that is not total is ``unknown``. The check does not check
    productivity: ``ones = 1 : ones`` is ``unknown``.

.. ghc-flag:: -ferase-total-proofs
    :shortdesc: Erase saturated calls to statically verified total zero-payload
        proof functions. Implied by :ghc-flag:`-O` and :ghc-flag:`-O2`.
    :type: dynamic
    :reverse: -fno-erase-total-proofs
    :category: optimization

    :default: off, enabled by :ghc-flag:`-O` and :ghc-flag:`-O2`.
    :since: 10.2

    Erase saturated calls to statically verified total functions that return
    a single-constructor, coercion-carrying, zero-payload proof type (such as
    ``(:~:)``, ``(:~~:)``, or ``Eq#``). This includes calls in ``case``
    scrutinees. GHC enables this flag by default at ``-O1`` (:ghc-flag:`-O`)
    and :ghc-flag:`-O2`, using the same precedence model as
    :ghc-flag:`-fenable-rewrite-rules` and :ghc-flag:`-fignore-asserts`.
    This optimization assumes finite, bottom-free
    arguments. On partial inputs, GHC can remove a call that would demand
    part of its argument. Pass :ghc-flag:`-fno-erase-total-proofs` to disable
    this optimization.

    GHC erases only bindings that carry a statically verified ``total`` verdict
    (either core-verified or certified by a ``totalityCheckPlugin``) from a
    ``{-# TOTAL f #-}`` pragma or from a module compiled with
    :ghc-flag:`-fwrite-totality`. GHC never erases unverified (``unknown``) or
    ``not total`` bindings, bindings that rely on ``TERMINATING``, or proofs
    built with ``unsafeCoerce``.

    Fast-and-loose reasoning on finite total inputs (Danielsson, Hughes,
    Jansson, and Gibbons, *Fast and Loose Reasoning is Morally Correct*,
    POPL 2006) justifies this optimization. Behavior is identical on all
    finite, defined inputs. On partial or infinite spines, skipping the proof
    traversal makes the result more defined instead of throwing an exception
    or diverging.

    Diagnostic and warning flags (:ghc-flag:`-Wnon-total-bindings`,
    :ghc-flag:`-Wterminating-pragmas`, and :ghc-flag:`-ddump-totality`) never
    attach totality verdicts and never change code generation.

Standard GHC plugins (:ghc-flag:`-fplugin=⟨module⟩`) work with
:extension:`DependentTypes`: source, renamer, splice, driver, interface,
typechecker (``tcPlugin``), defaulting, and hole-fit plugins run normally, and
``installCoreToDos`` Core-to-Core passes execute under Dependent Core Lint
before post-optimization source-equation verification. A term call in a type
that GHC cannot reduce elaborates to a deterministic equationless closed type
family (``U:<name>``), so a ``TcPlugin`` can inspect the call (see
:ref:`type-family-rewriting-with-plugins`). A ``typeEvalPlugin`` can supply
nominal equality evidence when open type evaluation of an application
gets stuck (see :ref:`type-evaluation-plugins`). A ``totalityCheckPlugin``
provides a fallback when GHC's built-in totality checker classifies an SCC as
``unknown`` (see :ref:`totality-checking-plugins`). Only active ``latePlugin`` hooks,
profiling, and JavaScript code generation reject native dependent Core.

With these hooks, a plugin can add its own checks and proofs. For example, it
can test an equality on small inputs and report a counterexample, prove
equations with equality saturation, send refinements to an SMT solver, or
search for a proof that fills a typed hole.

An external companion package provides standard data structures on top of
:extension:`DependentTypes`:

- ``dependent-base`` (`TharkunAB/dependent-base <https://github.com/TharkunAB/dependent-base>`_):
  standard library modeled on ``linear-base``, reusing ``base`` runtime types
  without wrapper allocation and providing ``Prelude.Dependent``,
  ``Data.{Nat,Fin,Vec,List,Sigma,Exists,Type.Equality}.Dependent``,
  ``Data.Decision``, and ``Data.{Nat,List,Vec}.Dependent.Properties``.

Implied extensions, reserved keywords, and diagnostics
------------------------------------------------------

:extension:`ExistentialTypes` and :extension:`ExtendedLet` are aliases of
:extension:`DependentTypes`: all three names share one extension state bit and
activate the same companion-extension bundle and
:ghc-flag:`-fwrite-source-equations` default (unless
:ghc-flag:`-fno-write-source-equations` is given). Enabling any of the three
implies :extension:`GADTs` (which implies :extension:`GADTSyntax` and
:extension:`MonoLocalBinds`), :extension:`DataKinds`, :extension:`PolyKinds`,
:extension:`TypeOperators`, :extension:`RankNTypes` (which implies
:extension:`ExplicitForAll`), :extension:`ScopedTypeVariables`,
:extension:`TypeApplications`, :extension:`TypeAbstractions`,
:extension:`StandaloneKindSignatures` (which disables :extension:`CUSKs`),
:extension:`EmptyCase`, :extension:`Modifiers`,
:extension:`RequiredTypeArguments`, and :extension:`ExplicitNamespaces`. It
does not imply :extension:`NoListTuplePuns` or
:extension:`ClassMethodHeaders`. A later ``No...`` flag or pragma overrides
any implied extension; ``-XNoExistentialTypes`` and ``-XNoExtendedLet`` turn
off the shared :extension:`DependentTypes` bit. :extension:`DependentTypes`
also permits unsaturated type-family and type-synonym applications at
unmatchable arrow kinds without implying :extension:`TypeFamilies` or
:ghc-flag:`-fprint-explicit-matchabilities`.

When these extensions are disabled, ``foreach``, ``exists``, and ``some``
remain ordinary identifiers::

    foreach :: a -> a
    foreach x = x

When :extension:`DependentTypes`, :extension:`ExistentialTypes`, or
:extension:`ExtendedLet` is enabled, GHC reserves ``foreach`` as a keyword
(and reserves ``∏`` when :extension:`UnicodeSyntax` is also enabled).
``exists`` and ``some`` are keywords only in type syntax. In term syntax they
remain ordinary identifiers, so ``import Control.Applicative (some)`` and a
function named ``exists`` keep working::

    {-# LANGUAGE DependentTypes #-}
    import Control.Applicative (some)
    import Data.List (List)

    digits :: Maybe (List Int)
    digits = some Nothing

A type variable cannot be named ``exists`` or ``some``.

With :ghc-flag:`-fwrite-ide-info`, ``.hie`` files record retained binder
visibilities, runtime index references, and opaque call indices.

Primary diagnostic codes for dependent definitions and term promotion:

- ``GHC-83605``: invalid dependent binder domain, unsupported retained pattern or
  application outside the static subset, unsigned retained function alias, or
  a checked equation or closed call that an active rewrite rule can change.
- ``GHC-43582``: dependent quantifier used in an unsupported type context.
- ``GHC-68947`` and ``GHC-64152``: a term or callback in a type needs checked
  source equations where an opaque call is not allowed, for example under
  :extension:`Strict`, with HPC, or with a ``SPECIALISE`` pragma for the
  function.
- ``GHC-70565`` and ``GHC-70566``: compile-time term evaluation failed, and
  the call cannot be an opaque type, for example because its result kind is
  not lifted.
- ``GHC-27432``: invalid use of ``GHC.Exists.Pack``, such as ``Pack`` without
  an explicit existential type, with the wrong arguments, or without
  :extension:`ExistentialTypes`.

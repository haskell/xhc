.. _gacodts:

Generalised algebraic codata types
----------------------------------

.. extension:: GAcoDTs
    :shortdesc: Allow codata observations and copattern equations.

    Accept codata declarations and equations that define a producer by its
    observations.

Declare a codata type with lowercase observation signatures in a
``data ... where`` declaration. The first argument of each observation has
the fully applied codata type. An observation can return a value of that
codata type at different indices.

This syntax requires a ``data`` declaration without a context, ``CTYPE``, or
a ``deriving`` clause. Data family instances and Template Haskell declaration
quotations cannot contain codata declarations. Observation blocks cannot
contain local type declarations. Observation signatures cannot contain
type splices or quasiquotes. Use a top-level type synonym in these cases.

.. code-block:: haskell

    {-# LANGUAGE GAcoDTs #-}

    data Stream a where
      hd :: Stream a -> a
      tl :: Stream a -> Stream a

    repeatS :: a -> Stream a
    hd (repeatS x) = x
    tl (repeatS x) = repeatS x

The two equations define ``repeatS``. Each defines what one observer returns
when applied to the result of ``repeatS``. Use an observer as an ordinary
function. For example, ``hd (tl (repeatS 42))`` returns ``42``.

Demanding an observation evaluates its receiver to weak head normal form.
The projection leaves the other fields lazy, including under
:extension:`StrictData`. Evaluating ``repeatS x`` to weak head normal form
leaves ``x`` and both observation bodies unevaluated.
The codata type and each observation result must have lifted types.
An observation may return a function such as ``Int -> Int#`` because the
function is lifted. An observation cannot return ``Int#`` directly, even
when the receiver refines an index.

To use logical arrows in the same module, enable :extension:`LogicalTypes`.
With :extension:`LogicalData`, mark the codata type with
``{-# PROGRAMMATIC T #-}`` where ``T`` is its name. In a :extension:`Logical`
module, the receiver arrow defaults to ``%L``. A coinductive value cannot
supply that premise. Declare the codata type in a separate module in this
case. The observation syntax currently requires a plain receiver arrow.

Write copattern equations at the top level. For local codata, put the type
declaration and its producers in the same declaration group. Keep the
applied equations of each producer adjacent. Write one equation per
observation and use the same number of producer arguments in each equation.
Use variable patterns, lazy variable patterns, or wildcards. Write an
unguarded right-hand side. Use a ``let`` expression for local right-hand-side
bindings.

With :extension:`Strict`, the selected equation follows the usual strict
argument rules. Mark a variable pattern with ``~`` to keep that argument
lazy.

A nullary producer requires exactly one signature in its declaration group.
The result type must name the codata type directly. For example, write
``ones :: Stream Int``, ``hd ones = 1`` and ``tl ones = ones``. Use the bare
producer name. Ordinary pattern syntax still applies to ``hd (ones)``.
Nullary clauses for different observations may be separated.

An imported codata type can have a producer that takes one or more
arguments. Import its named constructor and use every observation in the
producer equations. The observation names can be qualified and can come
from a re-export of the original names. For example, with
``import qualified Streams as S``:

.. code-block:: haskell

    repeatS :: a -> S.Stream a
    S.hd (repeatS x) = x
    S.tl (repeatS x) = repeatS x

This works if ``Streams`` exports the named constructor for ``Stream`` as well
as ``hd`` and ``tl``. An import that hides the constructor lets the client
observe values but does not permit copattern construction. A declaration
with private generated storage permits copatterns in its declaration group.
A SOURCE import cannot grant construction access.
With :extension:`ExplicitLevelImports`, the constructor and observations must
be available at the producer's level.

An observation block can include one named prefix constructor with implicit
quantification. Give it one plain field for each observation, in observation
order, and return the codata type at its declared parameters. Field types can
use names, ordinary type application, ``->``, lists, and boxed tuples. Each
constructor field and its observation result must use the same type syntax
up to parentheses. For example, put
``Cons :: a -> Stream a -> Stream a`` alongside ``hd`` and ``tl`` above.
An explicitly named constructor can be exported and matched like an ordinary
data constructor. Its fields remain lazy and do not provide structural
decreases. A refined observation block uses a private constructor.

Put the receiver first in each observation
signature and use implicit outer quantification. The receiver lists the
declared codata parameters in order. With :extension:`GADTs` or
:extension:`TypeFamilies`, one parameter can be replaced by a promoted
constructor applied to distinct type variables. Write the promotion tick
on that constructor. For example, with :extension:`DataKinds`,
``peek :: Prefix ('Succ n) a -> a`` is available only at successor indices.
Each producer still provides a clause for every observation. Bind new type
or kind variables that occur only in the result with a ``forall`` inside
that result. Enable :extension:`RankNTypes` for a written higher-rank result.
Ordinary clients can use an exported observer without enabling
:extension:`GAcoDTs`.

GHC checks codata for strict positivity. It does not use projections from
codata as structural decreases and does not treat a codata value as a finite
logical result. The unsized ``repeatS`` above works at any finite observation
depth. The totality checker reports recursion without a decrease as unknown
for this definition. It can certify recursion that decreases on inductive
inputs. With :extension:`SizedTypes` it can also check sized corecursion.

For example, ``delay`` gives the tail equation a size ``j`` smaller than
the current size ``i``. The ``TOTAL`` pragma requires GHC to verify the
producer. GHC accepts the recursive call at ``j`` and reports the definition
as productive::

    {-# LANGUAGE DependentTypes, GAcoDTs, SizedTypes #-}
    import GHC.Size

    data SizedStream (s :: ExtSize) a where
      shead :: SizedStream s a -> a
      stail :: SizedStream s a -> Delayed s (\j -> SizedStream (Fin j) a)

    {-# TOTAL repeatS #-}
    repeatS :: forall (i :: Size) a. a -> SizedStream (Fin i) a
    shead (repeatS x) = x
    stail (repeatS x) = delay @(Fin i) (\ @j -> repeatS @j x)

The tail equation ``stail (repeatS x) = stail (repeatS @i x)`` calls the
producer at the same size, so the check fails.

The observation equations follow Agda coinductive records. See also
`Dualizing Generalized Algebraic Data Types by Matrix Transposition
<https://doi.org/10.1007/978-3-319-89884-1_3>`_.

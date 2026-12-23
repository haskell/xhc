# Native transport from Haskell source

This standalone example compiles a checked transport declaration for an erased logical Nat index. The input is a Haskell `.hs-boot` source file with one exported signature and no definition. GHC gets the module name from the header and applies the usual package and source flags. The example uses a file named `retag-declaration.hs-boot` to declare the module `Sample.Transport`. [Declaration](retag-declaration.hs-boot) · [Indexed data and family](Rows.hs)

The compiler checks the two indexed types at their actual common logical binder. The family cases must supply a common finite base. Each step must expose the same number of successor constructors around its own recursive call on the lexical predecessor. This covers `Join n 'Start` and `n` with one successor in each step, and two independent doubling definitions with two successors in each step. The resulting native function returns its payload with the usual lazy evaluation behavior. The output is a normal opaque `.hi` and a matching `.o` for the declared function. An importing module can call it at an open logical index. [Client](RowClient.hs)

Use `--proof SOURCE BINDING` to require a matching retained induction definition. GHC checks the named definition in ordinary Haskell source. Its retained logical Nat binder and its ordered `:~:` endpoints must agree with the transport's erased binder and indices. The accepted proof has two unguarded equations. The base returns `Refl`. The successor matches on the same proof at the lexical predecessor and returns `Refl` in that branch. The native producer independently checks the family equations before generating any code. The proof file is checked only at compile time. [Retained proof](RetainedProof.hs)

Proof mode requires GHC's normal `-fwrite-if-self-recomp` setting. The interface records the proof file and the extra source files GHC reports, including CPP includes. The normal producer freshness check compares their contents. A proof edit requires a fresh check and may leave the exported ABI unchanged. Run the standalone producer again to certify the changed source.

Use `--definition` with an ordinary `.hs` module to write the transport and its private proof together. The module has two complete signatures, two function bindings and one export. GHC renames the entire module, checks both signatures and typechecks the private retained proof. The tool checks the transport body directly after renaming. It accepts one unguarded equation of the form `transport xs = reflectEq (proof n) xs`, with `type n` also allowed in place of `n`. It checks the resolved identities of `reflectEq`, the local proof, the lexical erased index and the bound payload. The declared input and result types select the direction of nominal equality. [Whole source example](WholeTransport.hs)

Definition mode records the original `.hs` as the producer source. Export the transport alone and keep the proof private. The compiled object contains the checked transport, and importing modules need only the ordinary interface and native object. The standalone tool checks this whole-binding form. Ordinary GHC compilation still uses its existing rules for `reflectEq` and erased variables.

Add `{-# OPTIONS_GHC -fchecked-native-nat-transport #-}` to the source module to use the ordinary driver. `ghc -c` and `ghc --make` write its normal interface and object. An importing module can use the ordinary compiler flags. The selected module may export its retained proof and one independent ordinary helper alongside the checked binding. Both keep their normal Haskell evaluation behavior. Default `-fno-code` checks the same declaration and makes its interface available in memory to a `--make` client. The native producer supports non-profiling object code. The flag participates in producer recompilation. [Whole source example](WholeTransport.hs) · [Driver options and limits](../../../users_guide/phases.rst)

Build the tool with an experimental GHC that exposes `GHC.Driver.NativeNatTransport` in the `ghc` package. Keep the tool and object files in a private directory.

```bash
example=$PWD/docs/dependent-haskell/examples/native-nat-transport
build=$(mktemp -d)
ghc --make -package ghc -i"$example" -outputdir "$build" -main-is NatTransportFromSource \
  "$example/NatTransportFromSource.hs" -o "$build/nat-transport"

bash "$example/run-example.sh" "$(command -v ghc)" "$(command -v ghc-pkg)" \
  "$(ghc --print-libdir)" "$build/nat-transport"
```

The runner creates a private package database and calls the tool from a separate directory. It checks the retained proof and both directions of the whole definition, including rejected definitions, and compiles source-hidden clients at `-O0` and `-O2`. The clients print `(17,27,True,True)`. They read the row head without forcing its tail and observe the original exceptions when they demand the payload or tail.

For your own declaration, pass the source path, a fresh output directory and the required GHC configuration flags. Use `-this-unit-id` to select the unit identity you will register. The argument after the declaration is the module output directory. The tool names the files from the declared module, including any module subdirectories. It prints the interface path followed by the object path.

```bash
"$build/nat-transport" "$(ghc --print-libdir)" /path/to/transport.hs-boot /path/to/new-output \
  --proof /path/to/Induction.hs rightIdentity \
  -package-env - -no-user-package-db -package-db /path/to/package.conf.d \
  -package-id my-schema-1 -this-unit-id my-transport-1 -O2

"$build/nat-transport" "$(ghc --print-libdir)" /path/to/Transport.hs /path/to/new-definition-output \
  --definition -package-env - -no-user-package-db -package-db /path/to/package.conf.d \
  -package-id my-schema-1 -this-unit-id my-transport-1 -O2
```

This path requires imports to be available through the selected package environment. A normal GHC boot compile emits boot artifacts. The standalone tool uses GHC's existing summary and typechecking operations for the `.hs-boot` input and asks the checked native producer for the implementation and normal interface. The supplied source needs no companion `.hs` or `SOURCE` import. The ordinary compiler has no new source syntax or build mode.

The current producer is limited to one checked transport under a non-profiling native NCG configuration. Build a fresh producer if its dependency snapshot changes. The example does not add a general induction reflection rule or a new form of FC evidence.

## Reuse the equality in a client

The transport can quantify over a lifted type constructor instead of naming a
particular vector type. The producer checks the same Nat equations and the
same type constructor on both sides:

```haskell
transport :: forall (n %L :: Length) (p :: Length -> Type). p (Join n 'Start) -> p n
transport xs = reflectEq (rightIdentity n) xs
```

An ordinary client can instantiate `p` with equality at the left endpoint.
The input `Refl` then proves reflexivity. The returned boxed proof relates
the two original endpoints, even when `n` is abstract.

```haskell
equality :: forall (n %L :: Length). Join n 'Start :~: n
equality = transport @n @((:~:) (Join n 'Start)) Refl
```

Matching the boxed proof lets the client's usual GADT checker reindex
its own data. [Complete producer](FiberTransport.hs) · [Client and direct reflexivity control](FiberClient.hs)

## Transport along list append right identity

The producer also checks an erased logical index over a closed list spine,
such as `[Bool]`. The type must have a nullary base constructor and one
step constructor. The step has ordinary finite data fields followed by
one recursive field of the same type. Each family must reduce at the base
to the same finite value. At the step it must preserve the data fields
in order and place its own recursive application on the lexical tail.
The source proof binds every step field and matches on its own proof
at that tail.

```haskell
type family AppendBits (xs :: [Bool]) (ys :: [Bool]) :: [Bool] where
  AppendBits '[] ys = ys
  AppendBits (bit ': tail) ys = bit ': AppendBits tail ys

rightIdentity :: foreach (xs %L :: [Bool]) -> AppendBits xs '[] :~: xs
rightIdentity [] = Refl
rightIdentity (bit : tail) = case rightIdentity tail of Refl -> Refl

transport :: forall (xs %L :: [Bool]) (p :: [Bool] -> Type). p (AppendBits xs '[]) -> p xs
transport payload = reflectEq (rightIdentity xs) payload
```

A client can pass a finite written list, such as `@'[False, True]`,
or use a lexical logical variable as a field, such as `@'[b]`.
With `NoListTuplePuns`, the tick is optional. Programmatic fields, stuck
family calls, and incomplete constructor applications are outside this
operand rule.

### Using the library equality conversion

For a transport with `p :: DepBase.Nat %U -> Type`, the result of
`transport @n` has the type `Leibniz (n DepBase.+ 0) n` from
`Data.Relation.Dependent`. The client can use the library's
`leibnizToEq` and `rewrite` directly.

```haskell
rightIdentity :: forall (n %L :: DepBase.Nat). (n DepBase.+ 0) :~: n
rightIdentity = leibnizToEq @(n DepBase.+ 0) @n (transport @n)

forward :: forall (n %L :: DepBase.Nat) a.
           Vec a (n DepBase.+ 0) -> Vec a n
forward xs = rewrite (rightIdentity @n) xs
```

Induction proves equality of the indices before the transport applies the
predicate. This works for a constant predicate as well as an injective one.
The client's `rewrite` is the ordinary library function. It pattern matches
on the boxed equality.

## Transport along associativity

A Nat transport can bind additional specified logical parameters of the
same kind. Put the induction index first in the transport signature.
Put the fixed parameters first in the retained proof, and forward them explicitly
when you apply the proof and when the proof calls itself.

```haskell
associate ::
  forall (m %L :: Length) (k %L :: Length). foreach (n %L :: Length) ->
  Join (Join n m) k :~: Join n (Join m k)
associate Start = Refl
associate (Next n) = case associate @m @k n of Refl -> Refl

transport ::
  forall (n %L :: Length) (m %L :: Length) (k %L :: Length) (p :: Length -> Type).
  p (Join (Join n m) k) -> p (Join n (Join m k))
transport payload = reflectEq (associate @m @k n) payload
```

This form checks a bounded motive over one binary Peano family.
The family must have the ordinary zero and successor equations for
every second argument. The producer uses these equations to check
finiteness under logical substitutions. The common base can stay
open in the parameters, as `Join m k` does here. At each step the
two reductions must put their own recursive endpoints under the
same successor context. The parameters stay erased in the native
entry, and the entry returns the original payload.

A module can expose the boxed equality directly with the same checked
premises and parameter order. Use the actual `Refl` constructor as
the result of the marker.

```haskell
assoc ::
  forall (n %L :: Length) (m %L :: Length) (k %L :: Length).
  Join (Join n m) k :~: Join n (Join m k)
assoc = reflectEq (associate @m @k n) Refl
```

The native entry contains the ordinary `Refl` value. An importing
module can observe it with `seq` or match on it to use the equality.

The external System DE formalization proves that equal, well-typed logical
natural-number scrutinees give equal instances of the same well-typed `L0`
motive in its calculus. It also proves call-by-need termination for the
erasures of its closed logical terms. A proof that connects the native
producer's motive checks and emitted code to these results through GHC
optimization and runtime execution remains open. The example emits the
producer at `-O2` and tests clients compiled at `-O0` and `-O2`.
[Induction motive lemma](https://github.com/TharkunAB/dependent-haskell-core/blob/52dbf5818eca62d1f0bca7bc55c4ff3b47fa5af4/src/DHCore/Dep/SystemDE/LogicalRel.hs#L929-L964) · [Call-by-need termination](https://github.com/TharkunAB/dependent-haskell-core/blob/52dbf5818eca62d1f0bca7bc55c4ff3b47fa5af4/src/DHCore/Dep/SystemDE/Soundness.hs#L1676-L1706)

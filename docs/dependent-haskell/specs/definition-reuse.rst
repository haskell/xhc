Incremental compilation by definition
=====================================

.. important::

   **DRAFT — NOT AUTHORITATIVE**

   The experimental flag ``-freuse-definitions`` uses the preceding
   interface of the edited module. It is off by default. This compiler
   ships no SQLite store or ``.hsql`` support. The multi-version cache
   and reuse of generated code are proposals. Their scope and order
   may change.

.. highlight:: haskell
.. header:: Local proposal draft for the experimental dependent Haskell compiler.
.. sectnum::
.. contents::

The aim is to shorten the time from saving a change to seeing the updated
program run or a test finish. This applies to ordinary Haskell programs,
including programs that use no dependent types. A proof that evaluates a
function in a type gives us an additional test of when reuse is safe.

The compiler distinguishes two uses of a function when deciding whether
to recompile an importer. With ``-freuse-definitions``, it can also reuse
checks of individual functions from the preceding build of the edited
module. A count of reused checks alone cannot tell us how much time a
developer saves.

An edit, a run and an undo
--------------------------

Consider two ordinary modules::

    -- Parser.hs
    module Parser (parseLine, render) where

    parseLine :: String -> Maybe String
    parseLine ('+' : xs) = Just xs
    parseLine _          = Nothing

    render :: Maybe String -> String
    render (Just xs) = xs
    render Nothing   = "ignored"

::

    -- Main.hs
    module Main where
    import Parser

    main :: IO ()
    main = getLine >>= putStrLn . render . parseLine

Build and run the executable after each save. Keep the build flags fixed.

.. list-table::
   :header-rows: 1

   * - Version of ``parseLine``
     - Input
     - Required output
     - Work to avoid
   * - A, as written
     - ``+one``
     - ``one``
     - None on a clean build
   * - B, replace ``'+'`` by ``'-'``
     - ``+two``
     - ``ignored``
     - Checking ``render`` again
   * - A, undo the edit
     - ``+three``
     - ``three``
     - Checking both functions again if A is still available

An unchanged calling convention can let ``Main`` keep calling the same
symbol. The executable must still link against the selected implementation.
If GHC inlined ``parseLine`` into ``Main``, the caller also needs new code.
Each run must read new input and perform the output action again.
A compilation cache may store code for ``main``. It must never answer a
run with a previous result of ``IO``.

With only the preceding interface, building B replaces A. Undo then misses
for ``parseLine``. With a store of past results, undo can find A, provided
its inputs still match. Changing an imported instance between the two
builds of A can make identical source require a new check.

What the compiler already checks
--------------------------------

Two fingerprints per declaration
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Under ``DependentTypes`` an importer can call ``f``, or it can also use its
definition to compute a type. GHC computes two fingerprints for a declaration.

* The **ordinary fingerprint** covers the type, fixity, rules, strictness,
  unfolding, totality verdict and certificates. It includes the kind of
  the function table, whether equations exist, whether the body is withheld
  and whether the table is structural. A dictionary includes the ordinary
  fingerprints of its method workers. A table used *in a type* still counts
  with its equations.
* The **full fingerprint** also covers the function's own equations and
  body for evaluation in types. GHC saves a separate ordinary fingerprint
  in ``mi_abi_ordinary_hashes`` only where the two differ.

Thus GHC can skip a caller after a body edit. It can still recompile
that caller if the exposed unfolding changes. See
Note [Ordinary fingerprints] in ``GHC.Iface.Recomp.Tables``.

``mkRecompUsageInfo`` in ``GHC.Iface.Make`` chooses **once per importing
module**. An ordinary source module can record ordinary fingerprints if
it has no plugins, reads no changeable external body and names no such
function table. Otherwise it records full fingerprints
for declaration uses. If publishing tables from final Core reads more
bodies or asks about rules, ``lateRecompUsageInfo`` revisits the usages.

There are also two relevant *module* hashes. For a ``UsageHomeModule``,
``checkModUsage`` in ``GHC.Iface.Recomp`` first compares the module ABI
hash (``mi_mod_hash``). If it changed, GHC checks the relevant exports and
individual declarations. A ``UsageHomeModuleInterface`` instead requires
the entire interface hash (``mi_iface_hash``) to match. This covers more,
including recompilation information, stored bindings and proof dependencies.
An edit to a comment can change it through the source hash.

In one replay of the `Nat equality edit`_ in a 214-module library build,
GHC recompiled 84 modules at ``-O0`` and 89 at ``-O1``. Of those, 77 and 79
respectively reported ``changed (raw)``. These counts bound how many
recompilations a finer interface check could avoid on this edit. Some
were necessary. This replay did not measure ``-freuse-definitions``.

.. _Nat equality edit: https://github.com/TharkunAB/dependent-libraries/commit/2b94bfb7f6f83e994b7b8017bc080c30ecc53f4c

Following a definition across modules
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Suppose ``B.viaBig`` calls ``A.big``. A field in ``C.Box`` uses
``viaBig`` in its type. Code in ``D`` may reduce that type knowing only
``Box``. After a change to ``big``, GHC might keep ``B.hi``. A hash copied
from ``B.hi`` for the old body of ``big`` would give the wrong answer.

Equations therefore refer to foreign tables by name. When a declaration
uses a table in a type, GHC follows the reachable closed families, including
auxiliary families. It reads current fingerprints from the defining
interfaces. It records the reached external tables as usages. The walk
crosses package boundaries, since an in-place rebuild can keep a unit ID.
It stops at fixed boot libraries. See Note [Fresh hashes of function tables]
in ``GHC.Iface.Recomp.Tables``.

Proof dependencies add further checks.

* ``GHC.Iface.DefinitionStamp`` records an ordinary fingerprint for
  ``DeclarationUse``. For ``BodyUse`` it also stamps the functions reached
  by equations in ``T:f`` or ``U:f``. Some private helpers and tables
  reconstructed from stored Core require a whole interface hash. A refused
  body use must never turn into a declaration use.
* ``GHC.Iface.StoredProof`` stamps logical certificate facts and evaluated
  definitions after Tidy. A certificate can be withdrawn if a fact cannot
  be stamped. Failure to stamp required equations is an error. A declaration
  stamp covers one step. A reader must also check the stamps below it.
  The stamps affect the interface hash, independently of the ABI.
* Installed proof dependencies can include transitive interface hashes and
  hashes of compiled libraries used for closed evaluation. GHC checks the
  recorded dependencies even when the proof producer has no source available.
  See Note [Installed proof dependencies] in ``GHC.Iface.Make``.

These checks have limits. For example, recompiling only a home provider
with ``-c`` can leave an intervening proof unchecked when a type ran code
whose body the interface omits. An installed proof can miss the first
foreign rule added in a previously unrecorded module. A declaration stamp
alone does not detect a new instance. See ``LIMITATIONS.md``, L15, and
Note [Rules that count for a module] in ``GHC.Iface.RuleScope``. Reuse
must retain the existing checks and decline cases it cannot validate.

Reuse from the preceding build
------------------------------

The experimental flag ``-freuse-definitions`` requires no language extension.
An unchanged build still takes the usual module shortcut.
If GHC must rebuild a module, it parses and renames the
current source first. It can then skip typechecking and desugaring some
top-level functions. It still runs the module passes that compute source
tables and totality, the optimiser, and code generation.

Which results qualify
~~~~~~~~~~~~~~~~~~~~~

A candidate has a complete signature that names only that function.
It has no ``SPECIALISE`` pragma.
GHC tries to solve its constraints separately so its evidence can be
reconstructed independently. If the check fails or leaves open constraints,
GHC restores the state and uses the ordinary checking path.

A hit requires all these checks.

1. ``oldIfaceWithoutSource`` runs ``checkVersions`` on the old interface
   with the old source hash. The other recompilation checks must pass.
   The compiler identity, module, old recompilation record and flags must
   match the cache key. Warning policy and solver limits count too.
   GHC identifies the compiler by interface and compiler versions, commit
   and the path, size and modification time of the executable. This key
   does not identify a replacement shared library. Use a clean build
   after replacing compiler libraries.
2. The imports, exports and remaining declarations must agree. These
   include types, classes, instances and functions without a complete
   signature. For the first version GHC treats them as one dependency.
3. The renamed binding, signature, pragmas and all reachable local
   functions must agree. Every candidate also depends on the functions
   mentioned by the remaining declarations. For example, a check can
   select an instance without naming the method it uses.
4. The relevant tables and instances must agree at the current checking
   round. A caller can change which round checks a callee. If Core contains
   a source position, the layout must also match.

GHC stores the desugared Core in interface syntax, facts about the source,
and the effects of the check. It resolves names in the current environment
and restores the uses of imports, tables, bodies, proofs and rules. Fresh
eligible definitions also pass through the stored Core representation.
See Note [When GHC can reuse a definition] in ``GHC.Tc.Reuse.State``
and Note [Core in the form that GHC stores] in ``GHC.HsToCore.Reuse``.

GHC checks coverage even with incomplete pattern warnings off.
A local or imported ``COMPLETE`` pragma can suppress a warning. It cannot
establish totality. If coverage depends on the pragma, GHC checks again
without it. A missing case, a second required form of Core, or a warning
such as a redundant constraint can prevent storage. If a check changes
state that GHC cannot replay, the function is ineligible.

Storage and switching modes
~~~~~~~~~~~~~~~~~~~~~~~~~~~

GHC writes ``ghc.reusable-definitions.v1`` as an optional field of the
primary ``.hi`` *after* fingerprinting. With ``-dynamic-too`` the second
interface omits it. The field can contain private Core. Distribute clean
builds with the option off.

An importer skips the field. The producer uses the same file snapshot
for the old interface and its cache, verifies a checksum and reads each
payload lazily after checking its keys. An absent, truncated or corrupt
cache gives a miss. The ordinary interface still has to be valid.
GHC checks the fingerprint of ``ghc.declaration-evidence.v1``, source
rule heads, installed proof dependencies and definition stamps independently
of the optional cache. Missing or inconsistent required fields invalidate
the interface. See Note [Declaration evidence in interfaces] in
``GHC.Iface.Binary``.

With ``-fforce-recomp`` GHC checks everything. Without the record for
self-recompilation, it cannot validate this cache.

Separate constraint solving and the Core round trip can change helper
names, evidence and even which equations GHC can extract. GHC records
the mode in the recompilation flags whether or not a function qualified.
Switching **on to off to on** forces a fresh check of each affected home
module at both transitions. Off omits the field. Re-enabling starts afresh.
This differs from changing the source **A to B to A** with reuse left
on. Neither sequence restores a previous build of the whole module.

The proposed multi-version cache
--------------------------------

`Unison's hash references`_ identify definitions by content and members
of a recursive cycle by index. For GHC we propose to address *compiler
results* this way. The ``.hs`` files still determine the program. Git
still records its history. Removing the entire cache must leave a clean
build with exactly the same obligations.

Identity and keys
~~~~~~~~~~~~~~~~~

Resolve each external name by unit, module, namespace and occurrence,
including the parent or instantiation where needed. Keep this identity
when hashing syntax and when reading a result. Two packages can declare
identical ``data Token = Token`` and still define distinct types.
Two functions with identical bodies can have different symbols, rewrite
rules and callers. Equal bytes can share storage. They cannot establish
a type equality or substitute one binding for the other.

Moving a definition within a module can preserve its key if its scope,
checking order and observable locations still agree. Renaming it or
moving it to another module changes its identity. Check it again unless
a phase can rebind every reference and validate the resulting names,
exports, evidence and symbols. Sharing stored bytes is independent of
this check.

Build the dependency graph for the phase at hand. Collapse each strongly
connected component (SCC) into one node. Give its members stable slots
ordered by their resolved identities. Encode local binders by scope and
internal recursive references by slot. Preserve binder spelling where it
affects output. Hash the whole group, including membership, signatures,
pragmas and references. A member is identified by the group and its slot.
A change to either side of a mutual recursion invalidates the group.
Never persist a compiler ``Unique`` as identity.

Use three separate keys. Here ``H`` fingerprints a tagged, versioned
encoding with explicit field boundaries.

.. code-block:: text

    request = H(phase, compiler, settings, owner, group, arguments)
    inputs  = H(request, ordered list of (question, answer fingerprint))
    result  = H(result format, encoded output and recorded effects)

A request finds candidate input records, possibly several. Its arguments
are those of the compiler operation. For example, a family reduction takes
a family, the actual types and the role. A check of ``parseLine`` takes
the renamed group. The string read by ``main`` is a runtime input.
Each input record points to a result. Keep the structured keys so GHC
can compare them, check the payload and explain a miss.

Include the exact compiler build and loaded libraries, target, unit graph,
package selection, language and safety modes, optimisation level, build
way, warning policy, trusted premises and checking limits where relevant.
Use the preprocessed source and track the options and files that produced
it. A new setting counts until shown irrelevant. Decline an operation
that reads untracked inputs.

.. _Unison's hash references: https://www.unison-lang.org/docs/language-reference/hashes/

What a check depends on
~~~~~~~~~~~~~~~~~~~~~~~

Record each question **before** consulting an internal cache. Include
failed lookups and abandoned attempts if they can affect the result.
Check answers against the current import graph and the current phase,
including whether a table was available at that point. A previous build
can have loaded interfaces that are now out of scope.

.. list-table::
   :header-rows: 1

   * - Question
     - Inputs that must still agree
   * - What is the type of this call?
     - Resolved name, checked signature, kinds, roles, multiplicities,
       modes and applicable declaration facts.
   * - Can this type reduce?
     - Actual arguments, local equalities, family axioms, equation and
       body uses, including each table reached and any withheld body.
   * - Which dictionary or family instance applies?
     - Visible candidates, overlaps, near matches and absence of a match.
       Include orphan dependencies and the selected evidence.
   * - Can a rule affect this expression?
     - Modules in scope, rule heads and activations, and any unfoldings
       the check followed. Include the answer that no rule applies.
   * - Can we certify this definition?
     - Coverage, applicable ``COMPLETE`` sets, positivity, termination,
       callee summaries, dictionary methods, assumptions and proof inputs.

Start with a fingerprint of a whole visible set when a more precise
lookup cannot yet be tracked. For example, adding the first matching
instance can invalidate a result that mentions no dictionary by name.
Retain full interface checks until a finer check covers every observation
they protect. Retain the module checks for exports, orphans and plugins.

`GHC proposal 108`_ defines ``pluginRecompile`` for a module. The
`committee discussion`_ explicitly left finer recompilation open.
Even a pure plugin can inspect the rest of the module before changing a
single binding. Its module fingerprint gives no list of those reads or
effects. Keep such modules out until a plugin can supply that contract.

.. _GHC proposal 108: https://ghc-proposals.readthedocs.io/en/latest/proposals/0108-plugin-recompilation.html
.. _committee discussion: https://github.com/ghc-proposals/ghc-proposals/pull/108#issuecomment-383332684

Validating and installing a result
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

1. Resolve the current source, build the groups and find candidates by
   request. Check each recorded question in order against current providers.
   Validate a prerequisite recursively or compute it again. Stop at the
   first changed answer. Later questions can depend on that answer.
2. On a miss, run the phase and record its actual reads and effects. If
   its output fingerprint is unchanged, consumers of that output may still
   qualify. This follows the `red-green algorithm in rustc`_. A reverse
   dependency index can find affected consumers quickly. The forward
   checks decide whether reuse is valid.
3. On a hit, verify the entry, resolve its free names and allocate fresh
   local identities. Check scope, types, roles, coercion endpoints and
   evidence dependencies before installing the group in its current place.
   Restore the effects a fresh check would have produced. Compute usages
   from current providers. Never copy their old interface hashes forward.
4. Unknown reads or writes, stale or absent providers, or a representation
   that loses information require a fresh check. Isolate speculative effects
   until validation succeeds. If isolation is impossible, restart at the
   module boundary. If the ordinary check rejects a program, propagate
   that failure. No older success can override it.

For example, after rebuilding ``Parser``, the ordinary answer for
``parseLine`` can be unchanged. A typecheck in ``Main`` that needs only
that answer can survive, even when another import forces ``Main`` to
rebuild. A caller that inlined A must also check its unfolding dependency.
A proof that used A's equations must check those equations. Each phase
can therefore reach a different decision about the same source edit.

Keep totality separate. Signatures can split the typecheck of mutually
recursive functions. A copied instance method can also introduce a cycle.
To cache verdicts later, use the SCC computed by the totality checker
after resolving dictionaries. Check its entire membership, Core, coverage,
size-change graphs, selected methods and external premises together. A
stored verdict for ``f`` must never justify a new verdict for ``g`` that
in turn justifies ``f``. Recompute whenever the obligations change.

Start with silent checks only. Include delayed warnings in this decision.
A later version may replay a diagnostic if it can reconstruct the exact
message, ordering, severity and span in the new source. Otherwise check
again. A position in a pattern failure or ``HasCallStack`` can also change
the running program. A moved definition must regenerate that position
or miss. A cached type or a successful Core Lint run alone cannot establish
any of these conditions.

.. _red-green algorithm in rustc: https://rustc-dev-guide.rust-lang.org/queries/incremental-compilation-in-detail.html

Extending the first set of candidates
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The current compiler checks the following cases afresh. Each can become
eligible once its dependencies and outputs are understood. An unsupported
phase can still use a result from an earlier phase.

* **Inferred bindings and methods.** Other bindings can refine a type
  before generalisation. Check the inference group together and track
  defaulting, dictionary selection and generated methods. Change a
  default or instance without editing the caller. Compare inferred types,
  selected evidence and runtime behaviour.
* **Rules, specialisations and boot interfaces.** A rule or final
  implementation may become available only after the early check.
  Validate again with the final rule set and real interface. Add a rule
  or change the implementation behind an unchanged boot signature.
* **Template Haskell, plugins and closed evaluation.** Splices, external
  files and compiled code can affect checking. Rerun effects
  that have no replay contract. Allow reuse around them when their
  outputs and dependencies are known. Change a splice input or replace
  an object without changing its ABI. Verify the new result and effects.
* **GHCi, HLS and instrumentation.** The stored Core cannot supply the
  checked syntax, source maps or live bindings these clients need.
  Preserve these separately or regenerate them. After a reload, check
  shadowing, breakpoints, hover types and diagnostics against a fresh
  load. Compare coverage and profiling locations after moving a binding.
* **Lossy encodings and deferred errors.** A linear case can lose its
  multiplicity and a proof parameter its location. Extend the encoding
  and check a round trip before reuse. For deferred errors, compare both
  the warning and the exception when the program demands the value.

A SQLite code store in ``.hsql``
--------------------------------

For the multi-version design we propose a local, self-contained SQLite
database, for example ``project.hsql``. `Unison moved to SQLite`_ for its
codebase. Here the database holds the code, its versions and the graph of
references. In a complete snapshot a developer can inspect version B of
``Parser.parseLine`` and find each caller and build that used it.
The code remains available after removal of the build directory.

Producing a ``.hi`` from ``.hsql``
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The main route is ``.hsql`` → ``.hi``. A build tool can request a normal
GHC interface for one module of a selected snapshot. Existing clients
need no SQLite support. The interface exposes only what GHC would publish.
Private code and other versions can stay in the database.

**Materialise for the current build.** Suppose a client needs ``Parser.hi``
from snapshot B, unit ``app``, module ``Parser``, ordinary source, static
way. Require a unique match. A dynamic or boot interface cannot satisfy
this request. Never select the latest version by name. Check the compiler
build, target, settings, source identity, usages and proof dependencies
against the requested build.

.. list-table::
   :header-rows: 1

   * - What B contains
     - How to produce ``Parser.hi``
   * - A saved interface that passes the checks
     - Verify the file digest and restore its bytes unchanged.
   * - Complete, validated compiler inputs but no interface image
     - Resume the matching compiler at the earliest required phase.
       Build and write a new interface.
   * - A stale premise or an incomplete record
     - Recheck from source if possible. Otherwise report the missing
       obligation and produce no interface for this build.

For native code, reconstruct the inputs to ``mkPartialIfaceWithRuleHeads``
in ``GHC.Iface.Make``. These include the tidied bindings, module details,
exports, imports, rule heads, withheld bodies, usages and proof stamps.
Restore or recompute the required backend information and foreign stubs.
Let ``mkFullIface`` compute the fingerprints. Use the normal driver and
``GHC.Iface.Binary.writeBinIface`` to emit the requested variant.
A checked Core expression alone cannot supply all these inputs. Never
splice edited rows into an old interface. Only exact extraction promises
the original bytes.

To run B, also select or generate matching ``Parser.o`` and ``Main.o``,
or bytecode for both modules. Validate their dependencies and libraries,
link or load the program and execute ``main`` anew.

**Extract for archival use.** Given the exact file key, verify the length
and digest and copy the bytes unchanged, even if a compatible GHC reader
is unavailable. An old interface can be extracted even when the current
build would reject it. Extraction grants no authority to reuse code or
accept a proof verdict.

What the database stores
~~~~~~~~~~~~~~~~~~~~~~~~

A compiler snapshot can contain the source bytes and checked Core before
optimisation, including private definitions. It can also contain simplified
Core, bytecode, objects and linked outputs with their build inputs. The A
and B snapshots can share ``render`` and contain distinct bodies for
``parseLine``. The graph can distinguish a symbolic call from a copy of
the old test in ``Main``.

The reverse route, ``.hi`` → ``.hsql``, is an optional, partial import.
Store the original file under an immutable content key. Preserve its
header, encoding tables, field order and every optional or unknown field.
Use the length and digest of the *whole file*. Neither ``mi_mod_hash`` nor
``mi_iface_hash`` identifies those bytes. Two files can differ only in
``ghc.reusable-definitions.v1``. For an unmodified file the contract is

.. code-block:: text

    extract(import(file)) == file       (byte for byte)

A compatible decoder indexes declarations, types, equations, unfoldings
and saved Core where present. Record each body's representation, binders,
evidence, references and completeness. A thin interface cannot recover
missing private definitions, source or objects. Mark absent forms
unavailable. Apply the usual checks before deriving an equation from an
unfolding. Preserve export restrictions. An opaque import supports only
extraction by key until a compatible reader validates it. See
``readBinIfaceHeader`` in ``GHC.Iface.Binary`` and ``mi_hsc_src`` in
``GHC.Unit.Module.ModIface``.

A possible schema
~~~~~~~~~~~~~~~~~

.. code-block:: text

    content(key, kind, encoding, length, bytes)
    snapshot(id, compiler, target, settings, provenance)
    parent(snapshot, previous)
    artifact(snapshot, unit, module, source_kind, way, kind, key)
    binding(snapshot, owner, name, group_key, slot, type_key)
    body(snapshot, group_key, slot, form, availability, code_key)
    reference(snapshot, code_key, use_kind, target_name, group_key, slot)
    check_result(request, inputs, observations_key, result_key)
    selected(output_root, generation, snapshot, inputs)

Store code and artifact bytes in ``content``. Each reference records the
full nominal target name. Keep the target group and slot unresolved when
the target is unavailable.

An index derived from an interface records the exact input key and decoder
version. Rebuild the index on a format change. Version the database
schema independently of GHC's interface format. A migration must preserve
the original bytes or leave the old database intact.

Record missing provenance explicitly. Never infer an exact compiler
build or target from the interface version alone.

Editing stored code
~~~~~~~~~~~~~~~~~~~

Keep ``.hs`` and Git authoritative by default. An edit creates a new
revision. Recheck affected groups and let GHC emit fresh usages and
proof metadata.

A future opt-in workflow could make a versioned mapping from names to
stored definitions authoritative. It would need explicit editing, merge,
backup and recovery rules before the database could hold the only copy of
a program. The default database remains disposable.

Publication, export and retention
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

* Give each output root a generation. On a mode change, bypass lookups
  and start a fresh generation for affected modules. A lookup needs an
  entry in the active generation even if the bytes already exist. Putting
  the flag alone in the key would allow on, off, then on to recover an old
  result. A missing generation record also requires a fresh check.
* Compile outside the write transaction. Readers pin a snapshot. SQLite
  permits one writer at a time. Serialise updates to each output path.
  Recheck inputs and generation, then commit the verified contents, graph
  and selection together after a successful build. Validate the output
  digests on use. A database commit cannot atomically replace external
  files. A failed build publishes no new selection.
* To export one file, copy the selected snapshot and its reachable
  content from one read transaction into a fresh database. To copy the
  whole store use `SQLite's backup API`_. Use rollback journal mode on
  the destination. Verify its integrity, references and digests. Close it,
  then rename it into place. Never copy just the main file of a live
  database in `write-ahead log mode`_. Its log can contain committed data.
* Keep pinned snapshots and their dependencies. Collect unreachable
  content under a space budget after readers release it. Corruption,
  conflicting results for identical inputs or a busy store require a
  fresh check. Failure to write a required build output remains an error.
* Keep the database private. Even an exact interface can contain private
  Core. Rich snapshots can disclose source, paths and earlier revisions.
  Review the entire selected closure before sharing. A digest alone does
  not establish trust in imported code or evidence.

.. _Unison moved to SQLite: https://www.unison-lang.org/blog/unison_2021-year-in-review/
.. _SQLite's backup API: https://sqlite.org/backup.html
.. _write-ahead log mode: https://sqlite.org/wal.html

From checked Core to a running program
--------------------------------------

Even at ``-O0`` the simplifier can move work between bindings. First run
the ordinary module pipeline through CorePrep and STG. Form code groups
from the bindings that reach the generator. A hit for a source group does not
imply a hit for a code group.

For each group, key code by the final input to the generator, calling
conventions, referenced layouts and symbols, target, backend, way and
code generation flags. Include any code generator state the group reads.
If a group depends on shared state that GHC cannot reconstruct, regenerate
the module. Test two possible backends independently.

Bytecode
    Save unlinked bytecode objects with symbolic references and their
    required literals and constructor information. Rebuild the current
    name-to-object map and resolve the references for each load. Allocate
    fresh closures and static data for the run. Never save interpreter
    pointers or evaluated thunks. See ``GHC.StgToByteCode`` and
    ``GHC.ByteCode.Linker``.

Native code
    Give private symbols stable, module-qualified identities. Save
    relocatable fragments with relocation records and dependencies on
    entry points, info tables and static references. Rebuild shared tables,
    foreign stubs and module initialisation once per module. Assemble the
    selected fragments into the normal object and run the normal linker.
    A changed layout or missing symbol invalidates the affected fragments.
    See ``GHC.StgToCmm`` and ``GHC.Cmm.Info.Build``.

For the parser, a call through an unchanged symbol can bind to B at link
time. Code containing the old character test must be replaced. Test both
by changing the input on every run. Compare program output, exceptions,
demand on unused arguments and side effects with a clean build.

`GHC proposals issue 508`_ is an open discussion of this goal.
The `optimisation example`_ shows why independent compilation is harder
at ``-O1`` and above. Inlining, strictness and worker/wrapper decisions
can change callers. Call sites in turn affect specialisation and
``SpecConstr``. Keep module optimisation intact. Any future attempt to
skip those passes must account for both directions and for shared floated
bindings and rules. Measure the effect on generated program speed too.

.. _GHC proposals issue 508: https://github.com/ghc-proposals/ghc-proposals/issues/508
.. _optimisation example: https://github.com/ghc-proposals/ghc-proposals/issues/508#issuecomment-1134295031

How to qualify each step
------------------------

Correctness
~~~~~~~~~~~

For every edit, compare a real incremental build with a clean build of
the edited source under the same flags. Check exit status, diagnostics,
interfaces, ABI, exported equations, certificates, totality and assumptions.
Inspect usage records separately. A skipped module can retain a previous
module hash for an unchanged use. Follow with another edit to verify that
the retained record still invalidates correctly. Run a source-hidden client
and the linked test. Repeat with ``--make`` and ``-c``.

Use ``-ddump-reused-definitions`` to report decisions and
``-dcheck-reused-definitions`` to check candidates again and compare
stored results. With ``-c`` add ``-fno-force-recomp`` after dump options.
The comparison itself can load an interface that real reuse would omit.
Always run the ordinary warm path as well.

The current ``ReuseEdits`` test covers these regressions.

* Define ``pick True = True`` with no ``False`` clause and
  ``use x = pick x``, both of type ``Bool -> Bool``. Under
  ``-ftotality-scope=logical -fwrite-totality -Wno-incomplete-patterns``
  add only ``{-# TOTAL use #-}``. Both builds must reject the claim
  with GHC-92844. A new caller obligation needs real coverage of ``pick``.
* With ``data T = A | B``, ``{-# COMPLETE A #-}`` and ``f A = True``,
  change only a comment. Under ``-ftotality-scope=all -fwrite-totality
  -Wnon-total-bindings`` both builds must report the missing ``B``
  (GHC-92842) and keep the verdict unknown.
* Import a type with constructors ``A :: T False`` and ``B :: T True``
  and the pragma ``{-# COMPLETE A #-}``. The pattern checker omits the
  warning for an empty case on ``T True``. Totality must still report
  the missing ``B`` with reuse off and after an edit with reuse on.
* With ``f :: Eq a => a -> a`` and ``f x = x``, a comment edit must keep
  the ``-Wredundant-constraints`` warning (GHC-30606) at its current span.

Repeat the warning cases with ``-Werror``. A failed check must leave
no successful entry for the failed input.

Extend ``ReuseEdits`` and ``ReuseReach`` for new cases. Use
``DepRecompBodyBigPlain`` and ``DepRecompBodyTable`` for the call and
equation paths, ``DepDefinitionStamps`` for stamps, ``DepRecompRuleModules``
for rule scope and ``DepInstalledProofRecomp`` for replaced packages.
Add the following pairs as each feature becomes eligible.

* Keep a signature but change a used body, then change an unrelated body.
  Reorder providers, remove one, and replace one with an identically
  spelled name from a different unit. Reject stale evidence.
* Add the first matching instance or rule, then remove it. Change a
  terminating recursive call into a non-decreasing one, directly and
  through a dictionary. No cached total verdict may survive the cycle.
* Move a partial match, change flags without editing source, truncate
  only the optional field, and delete the cache. Test both mode switches
  with and without eligible functions. Interrupt one of two concurrent
  builds and verify the result in a fresh process.

For ``.hsql``, omit the saved image from a rich snapshot. Produce
``Parser.hi``, compile a client without provider source and compare its
behaviour with a clean build. Repeat after editing the parser and after
undo. Remove a required input and its source fallback. Require a diagnostic.
Reject stale proofs and ambiguous or incompatible variants.

Separately import ordinary, dynamic and boot interfaces, including one
with an unknown field. Remove the originals. Extract each by key without
a decoder and compare every byte. Repeat after migrating the index and
exporting during a concurrent build. Refuse extraction of corrupt bytes.

Time to the next correct result
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Measure from save to the end of one fixed test or executable run. Include
the build tool, compiler startup or worker request, checking, optimisation,
code generation, linking or loading and execution. Also record time to the
first diagnostic on a bad edit. Use the same compiler, dependencies, flags
apart from reuse, machine limits, parallelism and inputs. Give both arms
equivalent warm workers or start fresh processes for both.

Pair runs with reuse off and on. Alternate their order and use separate
output trees. Report clean setup, unchanged rebuilds, one ordinary body
edit, a repeated edit sequence, undo, a public API change, a dependency
change and a failing edit followed by its repair. Include a small executable,
a larger application and a proof-heavy library. Check outcomes before
comparing times.

Report the sample count, median and 95th percentile of end-to-end times
and paired differences for each workload. Break down the critical path,
including hashing, validation, decoding and writing. Report allocation,
peak memory, disk use, hit and miss counts by phase and reasons for misses.
Count all edited and downstream modules. A large hit count can save little
time when startup, linking or the test dominates.

Order of implementation
~~~~~~~~~~~~~~~~~~~~~~~

1. Qualify reuse from the preceding interface. Keep the two-hash
   checks. Compare fresh builds across modes as well as within each mode.
   Explain any changes in evidence or exported tables before landing.
2. If rebuilding importers dominates, record precise observations across
   modules. Compare candidate results with fresh checks. Replace a coarse
   check only after its negative tests pass.
3. For ``.hsql``, build ordinary interfaces from rich snapshots and check
   the lossless round trip for imported files. Measure the cost of several
   versions against the benefit on repeated edits.
   Check undo, eviction and concurrent builds. Extend reuse to methods,
   inferred bindings or verdicts when their dependency groups are known.
4. If code generation dominates, try ``-O0`` bytecode and native fragments
   separately. Keep the ordinary path for every unsupported case. Consider
   optimised reuse only after measuring the remaining cost.

Choose each later step from the measured delay in the development loop.
If validation costs more than the work it replaces, narrow the eligible
workload or stop at the previous step.

# xhc

xhc is an independent, experimental fork of the
[Glasgow Haskell Compiler (GHC)](https://gitlab.haskell.org/ghc/ghc).
The name comes from the discussion on X that sparked the project.

Hosting under `github.com/haskell` gives xhc no special status and does not
imply endorsement by the Haskell GitHub organization or the GHC project.

**Do not use xhc in production.** Use a [GHC release](https://www.haskell.org/ghc/)
for production work.

## What we're trying

How far can we push GHC if large language models (LLMs) do more of the work?
We're using xhc to try ambitious changes to the compiler and to experiment
with how we review them. LLMs can implement changes, review pull requests,
and evaluate the results.

**Some pull requests may be merged without human review.**

If an experiment works well, we may propose it to
[upstream GHC](https://gitlab.haskell.org/ghc/ghc/-/wikis/working-conventions/fixing-bugs)
through the project's usual review process.

## Inspiration

These projects inspire xhc:

- [aihc](https://github.com/ai-haskell-compiler/aihc) is a new Haskell compiler
  built as a series of reusable libraries. It implements many great ideas.
- [Dependent Haskell in GHC](https://plfh.tharkun.se/overview/) by
  Matthías Páll Gissurarson is an experimental
  [fork of GHC](https://github.com/TharkunAB/dependent-ghc) that adds
  `-XDependentTypes`. See the
  [announcement](https://discourse.haskell.org/t/ann-experimental-dependent-types-in-haskell-fork/15214).

## Git history

This repository includes GHC's history through
[`b4971ccc88`](https://gitlab.haskell.org/ghc/ghc/-/commit/b4971ccc88775996254da67c9f28c00e2decaaf4).
We replayed those commits in Git's SHA-256 format. You can use `git log` and
`git blame` across the fork. For original SHA-1 commit IDs and signatures,
see [GHC on GitLab](https://gitlab.haskell.org/ghc/ghc/-/commits/b4971ccc88775996254da67c9f28c00e2decaaf4).

In the replayed history, each submodule path records its upstream commit
as a text file. The [first xhc commit](https://github.com/haskell/xhc/commit/44cbf195f72263c5412b267357e784cd6aa9abaa68a258f648970d68a842ae8f)
includes the pinned dependency sources directly and lists their revisions.

## Trying an experiment

Open a pull request here with the idea, what changed, and how you checked it.
For a compiler fix, a small program that used to fail makes a useful test.
For an optimization, include the benchmark and the before-and-after numbers.
See the [review guide](.github/REVIEWING.md) for what CI checks and when to
ask a maintainer for a closer look.

Please report bugs in the [xhc issue tracker](https://github.com/haskell/xhc/issues).
If the bug also occurs in upstream GHC, you can report it on the
[GHC issue tracker](https://gitlab.haskell.org/ghc/ghc/-/issues).

CI must be free to run. Use only standard GitHub-hosted runners on public
repositories and avoid services that charge for usage.

## Building xhc

This snapshot includes the source of GHC's pinned submodules. A regular
clone is enough.

```sh
git clone https://github.com/haskell/xhc.git
cd xhc
```

You'll need GHC 9.10 or later, cabal-install 3.12 or later, Happy, and Alex.
See the [GHC build prerequisites](https://gitlab.haskell.org/ghc/ghc/-/wikis/building/preparation)
for platform-specific instructions.

Build with [Hadrian](hadrian/README.md).

```sh
cabal update
./boot
./configure
hadrian/build
```

On Windows, use `./configure --enable-tarballs-autodownload` to fetch the
build tools and run `hadrian/build.bat` in place of `hadrian/build`.

See the [GHC Building Guide](https://gitlab.haskell.org/ghc/ghc/-/wikis/building)
and [HACKING.md](HACKING.md) for more on the compiler and its build system.

## Acknowledgements

xhc builds on the work of the [GHC team](https://gitlab.haskell.org/ghc/ghc-hq/-/blob/main/team.mkd)
and the many people who have contributed to GHC over the years. Thank you.

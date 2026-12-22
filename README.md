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

## Where the history starts

xhc starts from a [snapshot of GHC at `b4971ccc88`](https://gitlab.haskell.org/ghc/ghc/-/commit/b4971ccc88775996254da67c9f28c00e2decaaf4).
GHC uses Git's SHA-1 object format and this repository uses SHA-256, so
we started a new history here. For earlier commits and blame, see
[GHC's history on GitLab](https://gitlab.haskell.org/ghc/ghc/-/commits/b4971ccc88775996254da67c9f28c00e2decaaf4).
The [first xhc commit](https://github.com/haskell/xhc/commit/540bb39a2524b259ac15197b6b1b81d59e3f511125238b2af951e18fe489a9a6)
lists the upstream source and revision of each included submodule.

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

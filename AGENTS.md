# Goals

We're building a new Haskell compiler that should be a drop-in replacement for GHC, but is progressing at agent speed.

In a world where the amount of code is growing exponentially, we need to compile and run Haskell programs much faster and more lightweight than is currently possible with GHC.

# Inspiration

[aihc](https://github.com/ai-haskell-compiler/aihc) is a new Haskell compiler that implements many great ideas.

# Ideas

This compiler is a fork of GHC. Programs and build tools that work with GHC should keep working with xhc, but we are not bound by the backwards compatibility of GHC's compiler API (the `ghc` library) the way GHC is.

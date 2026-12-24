#!/usr/bin/env bash
# Copy the part of aihc-parser that xhc uses into compiler/GHC/Parser/Aihc.
#
# Usage, from the root of the repository:
#
#   utils/vendor-aihc-parser.sh /path/to/aihc-parser
#
# aihc-parser (https://github.com/ai-haskell-compiler/aihc-parser) is in the
# public domain (Unlicense). xhc takes its syntax tree, its lexer and its
# "flat" parser. These parts do not need megaparsec or prettyprinter, which
# are not boot packages. The script renames the modules from Aihc.Parser.* to
# GHC.Parser.Aihc.* and changes nothing else. The modules that replace the
# megaparsec parts are in this repository and the script does not touch them:
#
#   GHC.Parser.Aihc                   ParserConfig
#   GHC.Parser.Aihc.Internal.Testing  the lexer exports that the flat parser needs
#   GHC.Parser.Aihc.Internal.Types    SourceSpan (PackedSourceSpan)
#
# xhc has patched the flat parser to build GHC's syntax tree (HsModule GhcPs)
# while it parses, with the helpers in GHC.Parser.Aihc.Build. The script does
# not copy the patched files: their headers say "and patched for xhc". To take
# a new revision of aihc-parser, merge its changes to those files by hand.
set -euo pipefail

src=${1:?usage: $0 /path/to/aihc-parser}
dst=compiler/GHC/Parser/Aihc
rev=$(git -C "$src" rev-parse HEAD)

files=(
  src/Aihc/Parser/Syntax.hs
  src/Aihc/Parser/Syntax/Core.hs
  src/Aihc/Parser/Lex.hs
  src/Aihc/Parser/Lex/*.hs
  src-flat/Aihc/Parser/Internal/Flat/Header.hs
)

cd "$src"
for f in ${files[@]}; do
  rel=${f#src/Aihc/Parser/}
  rel=${rel#src-flat/Aihc/Parser/}
  out=$OLDPWD/$dst/$rel
  mkdir -p "$(dirname "$out")"
  {
    # The ghc library uses GHC2024 and NoImplicitPrelude. aihc-parser uses
    # GHC2021 with the implicit Prelude.
    echo '{-# LANGUAGE GHC2021, ImplicitPrelude #-}'
    echo "-- Vendored from aihc-parser $rev ($f) by utils/vendor-aihc-parser.sh."
    echo '-- Do not edit: change aihc-parser and run the script again.'
    perl -pe 's/\bAihc\.Parser(?=[.\s(),]|$)/GHC.Parser.Aihc/g' "$f"
  } > "$out"
done
echo "$rev" > "$OLDPWD/$dst/VENDORED_REVISION"

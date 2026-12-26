#!/usr/bin/env bash
# Build the browser game into _site/. Pass --fast to skip the size optimisation.
set -euo pipefail
cd "$(dirname "$0")/../.."

export PATH="$PATH:$HOME/.ghc-wasm/binaryen/bin:$HOME/.ghc-wasm/nodejs/bin"
wasm_cabal=(cabal --project-file=cabal-wasm.project --builddir=dist-wasm)

"${wasm_cabal[@]}" build -v1 -j5 exe:central-bank-web
wasm=$("${wasm_cabal[@]}" list-bin -v0 exe:central-bank-web)

ci/scripts/build-texts.sh --only
node "$(wasm32-wasi-ghc-9.12 --print-libdir)/post-link.mjs" -i "$wasm" -o dist-web/ghc_wasm_jsffi.js
if [[ "${1:-}" == --fast ]]; then
  cp "$wasm" dist-web/game.wasm
else
  wasm-opt -Oz --enable-bulk-memory --enable-nontrapping-float-to-int \
    --enable-sign-ext --enable-reference-types --enable-simd \
    "$wasm" -o dist-web/game.wasm
fi
ls -lh dist-web/game.wasm
ci/scripts/assemble-web.sh

#!/usr/bin/env bash
# Put the page together in _site/, from the static files and what the builds left in
# dist-web/. Everything but index.html goes into a folder that is named after the contents:
# a browser may keep each file for a while, and must never mix those of two versions.
set -euo pipefail
cd "$(dirname "$0")/../.."

parts=dist-web
for part in game.wasm ghc_wasm_jsffi.js texts.json; do
  [[ -f "$parts/$part" ]] || { echo "$parts/$part is missing: run ci/scripts/build-web.sh" >&2; exit 1; }
done
cp central-bank-web/static/* "$parts/"

version=$(cd "$parts" && cat -- * | git hash-object --stdin | cut -c1-12)
rm -rf _site
mkdir -p "_site/$version"
cp "$parts"/* "_site/$version/"
rm "_site/$version/index.html"
sed "s|{{version}}|$version|g" "$parts/index.html" > _site/index.html
echo "_site/ holds version $version"

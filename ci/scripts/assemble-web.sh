#!/usr/bin/env bash
# Put the page together in _site/, from the static files and what the builds left in
# dist-web/. Everything but index.html goes into a folder that is named after the contents:
# a browser may keep each file for a while, and must never mix those of two versions.
# The page also gets the title of texts/ja.yaml, for sites that show a card for a link.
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
cp central-bank-web/card/card.png _site/ # Not in the folder, so that its address lasts.
card=$(git hash-object central-bank-web/card/card.png | cut -c1-12)
node - "$parts" "$version" "$card" > _site/index.html <<'END'
const { readFileSync } = require("node:fs");
const [parts, version, card] = process.argv.slice(2);
const entities = { "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;" };
const title = JSON.parse(readFileSync(`${parts}/texts.json`, "utf8")).title.replace(/[&<>"]/g, (c) => entities[c]);
const values = { version, card, title };
const page = readFileSync(`${parts}/index.html`, "utf8");
process.stdout.write(page.replace(/\{\{(\w+)\}\}/g, (_, name) => values[name]));
END
echo "_site/ holds version $version"

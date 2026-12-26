#!/usr/bin/env bash
# Check central-bank-web/texts/ja.yaml and put it into _site/. Enough after a change of the
# texts, if the game has been built before: reload the page to see them.
set -euo pipefail
cd "$(dirname "$0")/../.."
mkdir -p dist-web
cabal run -v1 exe:central-bank-texts -- central-bank-web/texts/ja.yaml dist-web/texts.json
[[ "${1:-}" == --only ]] || ci/scripts/assemble-web.sh

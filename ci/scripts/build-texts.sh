#!/usr/bin/env bash
# Check central-bank-web/texts/ja.yaml and write _site/texts.json. Enough after a change
# of the texts: reload the page to see them.
set -euo pipefail
cd "$(dirname "$0")/../.."
mkdir -p _site
cabal run -v1 exe:central-bank-texts -- central-bank-web/texts/ja.yaml _site/texts.json

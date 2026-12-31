#!/usr/bin/env bash
# Draw central-bank-web/card/card.png, the picture that other sites show for a link to the
# game, from card.html and the title in texts/ja.yaml. Run it after changing either, and
# commit the picture: CI has neither the browser nor the fonts. Needs Chrome and ImageMagick.
set -euo pipefail
cd "$(dirname "$0")/../.."

chrome=${CHROME:-/Applications/Google Chrome.app/Contents/MacOS/Google Chrome}
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

title=$(sed -n 's/^title: *//p' central-bank-web/texts/ja.yaml)
sed "s|{{title}}|$title|" central-bank-web/card/card.html > "$work/card.html"
"$chrome" --headless --user-data-dir="$work/profile" --no-first-run --hide-scrollbars \
  --force-device-scale-factor=1 --window-size=1200,630 \
  --screenshot="$work/card.png" "file://$work/card.html" 2> /dev/null
# Fewer colours, since some sites refuse pictures of more than a few hundred kilobytes.
magick "$work/card.png" -strip -dither None -colors 256 -define png:compression-level=9 \
  "PNG8:central-bank-web/card/card.png"
magick identify central-bank-web/card/card.png

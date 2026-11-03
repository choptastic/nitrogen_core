#!/bin/sh
# Build the browser bundle for the #tiptap{} element.
#
#   priv/tiptap/src/main.js  ->  priv/www/tiptap.js
#
# Tiptap is published as ESM only, so the element ships a pre-built bundle
# (like gallery.js and map.js) and pages load it with a plain <script>.
# Re-run this after changing src/main.js or bumping the dependencies.

set -e

HERE=$(cd "$(dirname "$0")" && pwd)
OUT="$HERE/../www/tiptap.js"

cd "$HERE"

if [ ! -d node_modules ]; then
    echo "tiptap: installing build dependencies (npm install)" >&2
    npm install --no-audit --no-fund
fi

npx esbuild src/main.js \
    --bundle \
    --minify \
    --format=iife \
    --target=es2019 \
    --legal-comments=none \
    --outfile="$OUT"

echo "tiptap: built $OUT"

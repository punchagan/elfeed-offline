#!/usr/bin/env bash

# Build the web app and package it as a tarball, to be served by the Elfeed web
# server from `elfeed-web-data-root'. The output doesn't depend on the platform.
#
# Needs the vendored JS dependencies: npm ci --prefix web/vendor

set -xeuo pipefail

VERSION="${1:-dev}"
OUT_NAME="elfeed-offline-${VERSION}"

# Build the web app
echo "Building elfeed-offline version ${VERSION}..."
dune build --release @web/dist --display=short

# Create a tarball of the web app
rm -rf "$OUT_NAME" "$OUT_NAME.tar.gz" "$OUT_NAME.tar.gz.sha256"
cp -r _build/default/web/dist "$OUT_NAME"
chmod -R u+w "$OUT_NAME"
cp LICENSE "$OUT_NAME"
# The screenshots are in screenshots/ in the tarball, not web/screenshots/
sed 's|file:web/screenshots/|file:screenshots/|g' README.org > "$OUT_NAME/README.org"
tar --format=posix -cf "$OUT_NAME.tar" "$OUT_NAME"
gzip -v9 "$OUT_NAME.tar"
shasum -a 256 "$OUT_NAME.tar.gz" > "$OUT_NAME.tar.gz.sha256"

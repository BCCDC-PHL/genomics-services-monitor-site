#!/bin/bash
# Build the public demo of the site into target/demo, ready to serve as
# static files (e.g. on GitHub Pages). The demo build generates its data
# in the browser, so there's no data directory to deploy.
#
# Run `npm install` first: it copies ag-grid's stylesheets into
# resources/public/css.

set -euo pipefail

cd "$(dirname "$0")/.."

rm -rf target/demo
npm run release:demo

cp resources/public/index.html resources/public/favicon.ico target/demo/
cp -r resources/public/css resources/public/images target/demo/

rm -f target/demo/js/manifest.edn

echo "Demo built in target/demo"

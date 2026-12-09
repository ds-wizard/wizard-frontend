#!/bin/bash

set -e

rm -rf ./dist/$COMPONENT
NODE_ENV=production ./node_modules/.bin/webpack
file=`find dist/$COMPONENT -name "main.*.js"`
# The patched elm/virtual-dom (packages/elm-kernel-replacements) keeps the app
# alive when browser extensions edit the page. Without it the build still
# succeeds, so check it is in. The bundle is minified, so look for a property
# name only the patched package uses (elmTree, on the DOM nodes it renders);
# replace-kernel-packages.mjs looks for _VirtualDom_createTNode in o.dat.
# Change both together if the patches change.
if ! grep -q "elmTree" $file; then
  echo "error: $file was compiled without the patched elm/virtual-dom." >&2
  echo "Run npm run replace-kernel-packages: it patches \$ELM_HOME/<elm-version>/packages for elm.json's elm-version." >&2
  exit 1
fi
./node_modules/.bin/uglifyjs $file --compress 'pure_funcs="F2,F3,F4,F5,F6,F7,F8,F9,A2,A3,A4,A5,A6,A7,A8,A9",pure_getters,keep_fargs=false,unsafe_comps,unsafe' | ./node_modules/.bin/uglifyjs --mangle --output $file

$(dirname $0)/build-info.sh

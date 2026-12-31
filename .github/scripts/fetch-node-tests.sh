#!/bin/sh
# gets node's own tests into vendor/node, for `gleam run -m node_tests` in
# spark/cli
set -eu
name="node-v26.11.1"
folder="$(cd "$(dirname "$0")/../.." && pwd)/vendor/node"
if [ -e "$folder" ]; then
  echo "$folder is there already"
  exit 0
fi
mkdir -p "$folder"
curl -fsSL "https://nodejs.org/dist/${name#node-}/$name.tar.gz" |
  tar -xz -C "$folder" --strip-components 1 "$name/test" "$name/lib"

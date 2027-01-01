#!/bin/sh
# gets the web platform tests that don't need a document into vendor/wpt, with
# the server that some of them talk to, for `gleam run -m wpt` in spark/cli
set -eu
commit="459f22f9dfa982f3d35a8d088858ef830c9f4b34"
folder="$(cd "$(dirname "$0")/../.." && pwd)/vendor/wpt"
if [ -e "$folder" ]; then
  echo "$folder is there already"
  exit 0
fi
mkdir -p "$folder"
cd "$folder"
git init -q
git remote add origin https://github.com/web-platform-tests/wpt
# the whole of it is over a gigabyte
git sparse-checkout set --no-cone \
  /wpt /wpt.py /docs/commands.json /tools/ /resources/ /common/ /interfaces/ \
  /media/ /FileAPI/ /WebCryptoAPI/ /compression/ /console/ /dom/abort/ \
  /dom/events/ /encoding/ /eventsource/ /fetch/ /hr-time/ /html/webappapis/ \
  /mimesniff/ /performance-timeline/ /resource-timing/ /streams/ /url/ \
  /urlpattern/ /user-timing/ /wasm/ /web-locks/ /webidl/ /webmessaging/ \
  /websockets/ /webstorage/ /workers/ /xhr/resources/
git fetch -q --depth 1 --filter=blob:none origin "$commit"
git checkout -q FETCH_HEAD

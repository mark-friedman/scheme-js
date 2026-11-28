#!/bin/zsh
# Fetches the Breakpad symbol file for the XUL of the Firefox these results
# profiled, from Mozilla's symbol server, and checks it is the same file:
# Firefox 160.0.1, macOS arm64, XUL's debug ID as the profile's `libs` give it.
# Not committed: 171 MB compressed, and Mozilla's.
#
#   zsh fetch_symbols.sh <dir>     writes <dir>/XUL.sym.gz
#
# A different Firefox has a different debug ID: read it from a profile's
# `libs` (the `breakpadId` of `XUL`) and fetch
# https://symbols.mozilla.org/XUL/<ID>/XUL.sym the same way.
DIR=${1:?}
ID=A6CD64F4606D3C3D96D4335BA02D56720
SHA256=10cd9d1f112a510764ee32f6525adf5671782ff476b1cf5b4394579a120ecc4a
mkdir -p "$DIR"
# The server redirects to its CDN, which holds the file gzipped and serves it
# so when asked; kept compressed, as `native_frames.mjs` reads it.
curl -sL -H 'Accept-Encoding: gzip' -o "$DIR/XUL.sym.gz" "https://symbols.mozilla.org/XUL/$ID/XUL.sym" || exit 1
echo "$SHA256  $DIR/XUL.sym.gz" | shasum -a 256 -c

#!/bin/sh
set -eu
cd "$(dirname "$0")"
# Also support the link in packages/vision.
if [ -f reacthome-vision.cabal ]; then
    cd ../..
fi
exec cabal run vision-export -- --all packages/vision/equipment tmp "$@"

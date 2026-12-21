#!/bin/bash
# Network Reliability Explorer V1.0.0. Double-click to start locally.
set -eo pipefail
cd "$(dirname "$0")"
rs="$NETREL_RSCRIPT"
if [ -z "$rs" ]; then rs="$(command -v Rscript || true)"; fi
if [ ! -x "$rs" ]; then
  echo "Open README.md for R installation and launch instructions."
  exit 1
fi
# Use the same R and libraries as the calling terminal.
export LC_NUMERIC=C
"$rs" --vanilla install.R
exec "$rs" --vanilla launch.R

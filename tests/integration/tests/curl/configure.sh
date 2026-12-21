#!/bin/bash
set -e; set -o pipefail

SCRIPT_DIR="$(cd "$(dirname "$0" )" && pwd)"
# With a static-only build, the curl tool links libcurl's curlx objects.
# A shared build recompiles those sources in src/ with different include paths.
(cd "$SCRIPT_DIR/repo" && ./configure --with-openssl --disable-shared --disable-docs --disable-symbol-hiding) 2>&1 > "$(basename "$0")".log

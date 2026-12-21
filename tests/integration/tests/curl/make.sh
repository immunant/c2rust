#!/bin/bash
set -e; set -o pipefail

SCRIPT_DIR="$(cd "$(dirname "$0" )" && pwd)"
make -C "$SCRIPT_DIR/repo" clean && rm -f compile_commands.json
bear -- make -C "$SCRIPT_DIR/repo" -j`nproc` 2>&1 \
    | tee `basename "$0"`.log

# Keep the production compile commands. The UNITTESTS build of tool_main.c omits main.
tmp=$(mktemp)
jq 'map(select((.arguments // []) | any(.[]; contains("DUNITTESTS")) | not))' "$SCRIPT_DIR/compile_commands.json" > "$tmp"
mv "$tmp" "$SCRIPT_DIR/compile_commands.json"

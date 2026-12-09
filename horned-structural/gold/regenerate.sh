#!/usr/bin/env bash
# Rewrite tests/gold/ from the fixtures in tests/ontologies/.
#
# Needs py-horned-owl 3.0.0 in a Python virtual environment, found as
# $PY_GOLD/venv. PY_GOLD defaults to the directory py-gold/ beside the git
# directory which the worktrees share.
set -euo pipefail

cd "$(dirname "${BASH_SOURCE[0]}")/.."
common=$(git rev-parse --path-format=absolute --git-common-dir)
python=${PY_GOLD:-$(dirname "$common")/py-gold}/venv/bin/python
if [[ ! -x $python ]]; then
    echo "no Python at $python; set PY_GOLD" >&2
    exit 1
fi

work=${CARGO_TARGET_DIR:-target}/gold
mkdir -p "$work" tests/gold
cargo build -q -p structural-gold
gold=${CARGO_TARGET_DIR:-target}/debug/structural-gold

for source in tests/ontologies/*.ofn; do
    name=$(basename "$source" .ofn)
    "$gold" normalise "$source" "$work/$name.ofn" "$work/$name.classes"
    "$gold" dump "$work/$name.ofn" > "$work/$name.ours.jsonl"
    timeout 300 "$python" -I -B gold/pho_dump.py \
        "$work/$name.ofn" "$work/$name.classes" > "$work/$name.jsonl"
    "$gold" skew "$work/$name.ours.jsonl" "$work/$name.jsonl"
    cp "$work/$name.jsonl" "tests/gold/$name.jsonl"
    echo "$name"
done

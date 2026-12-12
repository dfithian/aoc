#!/usr/bin/env bash
set -e
cd "$(dirname "$0")"
today=$(date +%d)
lastday=$(find ../src/bin -type f -name "*.rs" | grep -v "day-$today" | sort | tail -n 1 | xargs basename | cut -d '.' -f 1 | cut -d '-' -f 2)
nextday=$(printf '%02d' $((10#$lastday + 1)))
mkdir -p "../input/day-$nextday"
touch "../input/day-$nextday/example.txt"
touch "../input/day-$nextday/input.txt"
cp "../src/bin/day-$lastday.rs" "../src/bin/day-$nextday.rs"
if ! grep "name = day-$nextday" ../Cargo.toml; then
    echo ""                      >> ../Cargo.toml
    echo "[[bin]]"               >> ../Cargo.toml
    echo "name = \"day-$nextday\"" >> ../Cargo.toml
fi
code "../src/bin/day-$nextday.rs"
code "../input/day-$nextday/input.txt"
code "../input/day-$nextday/example.txt"

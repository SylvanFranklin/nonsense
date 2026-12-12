#!/usr/bin/env bash
# Compiles a set of papers ahead of time so the website only loads files.
# Usage: site/build.sh [OUT_DIR]   (env: SEEDS, default 24; JOBS, default 4)
set -euo pipefail
cd "$(dirname "$0")/.."
out=${1:-_site}
seeds=${SEEDS:-24}
jobs=${JOBS:-4}
levels=(15 25 35 50 65)

rm -rf "$out"
mkdir -p "$out/papers"
cp site/index.html "$out/"

for s in $(seq 1 "$seeds"); do
  for l in "${levels[@]}"; do echo "$s $l"; done
done | xargs -P "$jobs" -n 2 sh -c '
  typst compile --root . --input seed=$1 --input length=$2 site/paper.typ "$0/papers/$1-$2-{p}.svg"
  typst compile --root . --input seed=$1 --input length=$2 site/paper.typ "$0/papers/$1-$2.pdf"
' "$out"

# manifest.json: levels, seed count and the page count of each paper.
{
  printf '{"seeds":%s,"levels":[%s],"pages":{' "$seeds" "$(IFS=,; echo "${levels[*]}")"
  sep=""
  for s in $(seq 1 "$seeds"); do
    for l in "${levels[@]}"; do
      n=$(find "$out/papers" -name "$s-$l-*.svg" | wc -l | tr -d ' ')
      printf '%s"%s-%s":%s' "$sep" "$s" "$l" "$n"
      sep=","
    done
  done
  printf '}}\n'
} > "$out/manifest.json"

echo "built $((seeds * ${#levels[@]})) papers in $out ($(du -sh "$out" | cut -f1))"

#!/usr/bin/env bash
# Run from the repo root with two -rtsopts builds and GNU time.
set -eu
before=${1:?baseline executable}
after=${2:?candidate executable}
dir=$(mktemp -d)
trap 'rm -rf "$dir"' EXIT
src=$(sed -n '/^(defsrc$/,/^)/p' keymap/template/us_ansi_100.kbd)
echo 'layers,round,build,elapsed_s,allocated_bytes,peak_rss_kib'
for layers in 1 10 50; do
  {
    echo '(defcfg input (device-file "/dev/input/event0") output (uinput-sink "bench"))'
    echo "$src"
    for ((i=0; i<layers; i++)); do
      echo "${src/defsrc/deflayer layer$i}"
    done
  } > "$dir/input.kbd"
  for round in {0..10}; do
    order=(before after)
    if ((round % 2)); then order=(after before); fi
    for build in "${order[@]}"; do
      /usr/bin/time -f %M -o "$dir/rss" "${!build}" --dry-run "$dir/input.kbd" \
        +RTS -N1 -t"$dir/stats" --machine-readable -RTS >/dev/null
      if ((round)); then
        awk -F'"' -v prefix="$layers,$round,$build" -v rss="$(cat "$dir/rss")" '
          $2=="allocated_bytes" {bytes=$4}
          $2=="total_wall_seconds" {wall=$4}
          END {if (!bytes || !wall) exit 1; print prefix "," wall "," bytes "," rss}
        ' "$dir/stats"
      fi
    done
  done
done

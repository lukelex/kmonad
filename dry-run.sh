#!/usr/bin/env bash
# Run this from the KMonad repo root so we can read the US ANSI template.
set -eu
before=${1:?Pass the path to KMonad before the change as the first argument.}
after=${2:?Pass the path to KMonad after the change as the second argument.}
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
  # Skip round 0 in the CSV. It warms up both builds.
  for round in {0..10}; do
    # Alternate so the same build doesn't always go first.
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

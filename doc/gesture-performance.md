# Gesture performance measurements

Linux, GHC 9.6.7, Cabal `-O1`, Docker development image, two RTS capabilities.
CPU seconds are the RTS `Total time` column, including GC. Allocations are
cumulative decimal GB. The benchmark verifies output using simulated devices.
These are individual runs on a shared host. Small CPU differences can be noise.

```sh
docker compose run --rm dev cabal bench typing --benchmark-options='20000 +RTS -N2 -s'
docker compose run --rm dev cabal bench typing --benchmark-options='combos 50000 +RTS -N2 -s'
docker compose run --rm dev cabal bench typing --benchmark-options='gestures 20000 +RTS -N2 -s'
```

## Existing keymaps

The combo workload includes plain typing, unrelated combos and overlapping
prefixes. Compare its rows separately from the ordinary typing workload.

| Workload | Revision | CPU s | GB |
|---|---|---:|---:|
| Combos | 676ab39 baseline | 15.566 | 8.851 |
| Combos | Advanced options, first pass | 16.309 | 8.899 |
| Combos | 2f7e60c direct uncontested pairs | 15.765 | 8.906 |
| Ordinary | 676ab39 baseline | 2.264 | 1.572 |
| Ordinary | 3d3746e Tap Dance | 2.312 | 1.574 |
| Ordinary | e033604 dynamic tapping term | 2.451 | 1.579 |
| Ordinary | Key Lock with unconditional filter | 2.572 | 1.601 |
| Ordinary | c54dc6a filter only when configured | 2.557 | 1.583 |
| Ordinary | a7d15db Layer Tap Toggle | 2.415 | 1.584 |
| Ordinary | Swap Hands with common lookup | 2.515 | 1.595 |
| Ordinary | d7d22cd separate mirrored lookup | 2.372 | 1.595 |
| Ordinary | 0c3b90a single-hook dispatch | 2.349 | 1.576 |

Tap Dance and Layer Tap Toggle share one timing implementation with one active
hook per phase. Dynamic tapping term reads the offset once per decision.
Ordinary typing still measured 3.8% more CPU and 0.3% more allocation than the
initial baseline. Repeat on dedicated hardware before drawing CPU conclusions.

## Enabled features

`gestures` verifies ordered tap combos, double taps and interrupted holds,
term adjustment and reset, key locking, layer locking by tap count, and
mirrored chords. Run a single case with e.g. `Dance 20000 0 quiet` in place
of `gestures 20000`. Other case names are `Ordered`, `Adjust`, `KeyLock`,
`TapToggle`, and `Mirror`.

| All six, 20,000 rounds each | CPU s | GB | Maximum residency MB |
|---|---:|---:|---:|
| e56e7de | 6.137 | 3.556 | 5.87 |
| e56e7de repeat | 5.801 | 3.562 | 5.87 |
| Cancel consumed timers and optimize single hooks | 6.436 | 3.488 | 0.85 |
| 0c3b90a optimize single hooks only | 5.654 | 3.491 | 5.80 |

Kept the single-hook optimization. Eager cancellation reduced live memory
under synthetic rapid typing but consistently cost more CPU. The existing
timer manager still retains pending notifications until their deadlines.

## Ordered tap combos after d6bdb12

Compared the Cabal-built binaries directly on the Linux host with `+RTS -N2 -s`.
For `Ordered 50000 0 quiet`, ran baseline/changed, changed/baseline, then
baseline/changed. The table reports medians for Ordered and single runs for
the two controls. All runs verified their output.

| Workload | CPU s before → after | Allocated MB before → after |
|---|---:|---:|
| Ordered, 50,000 rounds | 1.605 → 1.600 | 870.3 → 829.7 |
| Ordinary, 20,000 rounds | 2.335 → 2.454 | 1,575.5 → 1,572.3 |
| Six gestures, 20,000 rounds each | 8.116 → 5.697 | 3,483.2 → 3,459.0 |

Ordered matching now checks the expected key directly. When a release
confirms a tap with no extra presses to replay, only the remaining keys
need release markers. Ordered allocation fell 4.7% (about 812 bytes per
round), and median p99 latency went from 16 to 15 µs. CPU results were
noisy: a separate baseline gesture run took 5.312 s. Neither control
establishes a CPU trend.

## Skipping stale timer notifications

Both builds include the ordered combo changes above and p99.9 reporting.
The candidate checks whether the unique hook tag is still active before
queuing a notification. The consumer still claims the hook atomically.
This avoids waking the input loop for consumed timers. The timer manager
still retains callbacks until their deadlines.

```sh
python3 bench/compare.py BASELINE CANDIDATE --rounds 30000 --capabilities 1 \
  --modes Dance TapToggle --samples samples.jsonl
```

Nine alternating pairs per gesture, Linux host, GHC 9.6.7 `-O1`. Each run
verified output. The comparison takes the median of the last four of five
windows, then compares paired runs. Latencies are in microseconds.

| Gesture | Paired allocation change | Paired throughput change | Median p99 | Median p99.9 |
|---|---:|---:|---:|---:|
| Tap Dance | −2.6% | +2.0% | 22 → 13.5 | 103 → 109 |
| Layer Tap Toggle | −4.7% | +5.7% | 9.5 → 9 | 135 → 118 |

Allocation decreased in all 18 pairs. Tap Dance p99 exceeded the variability
threshold, so the comparison returned inconclusive (exit 2). The p99.9
values are diagnostic only.

With `+RTS -N2 -s` and no CPU pinning, five alternating pairs of 20,000
rounds also showed lower total allocations in every gesture pair. Median
CPU seconds changed from 1.506 to 1.525 for Dance and 1.768 to 1.944 for
TapToggle. The latter was slower in four of five pairs. Ordinary typing
(10,000 rounds) went from 1.796 to 1.750 CPU seconds, with paired changes
from −24% to +12%. Timing varied too much to establish a general speedup
or rule out a two-capability slowdown. Retained for the allocation savings.

Repeating `compare.py` with `--rounds 20000 --capabilities 2` (nine pairs)
gave −3.6% bytes/round for Dance and −6.3% for TapToggle. Paired throughput
changed by −1.3% and −4.7%, respectively. TapToggle throughput was
inconclusive (7% median absolute deviation). Median p99.9 changed by at
most 1 µs in both workloads.

For a contention check, pinned the `-N2` benchmark to CPUs 0 and 2 and
ran `yes >/dev/null` on CPU 2. All five alternating pairs per gesture
verified output at 20,000 rounds. These are whole-run medians.

| Gesture | CPU s | Allocated MB | p99 µs | p99.9 µs |
|---|---:|---:|---:|---:|
| Dance | 39.082 → 34.599 | 900.6 → 865.4 | 12,082 → 10,335 | 19,818 → 19,836 |
| TapToggle | 36.888 → 33.726 | 956.6 → 903.4 | 8,466 → 8,462 | 9,014 → 9,065 |

Both workloads used less CPU under this load. The extreme tail remained
roughly unchanged. This synthetic load does not resolve the timing
variability in the unloaded runs.

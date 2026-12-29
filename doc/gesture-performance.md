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

# KMonad dry-run benchmark

With 10 layers, `kmonad --dry-run` went from 230 ms to 20 ms. The parser
used to try key names one at a time. Now it looks up the whole name in a
hash map.

I copied the US ANSI `defsrc` into each layer so the parser has to read
every key name again. I'd expect a smaller difference if most of your
layer is `_`.

These are the medians of 10 runs per build from `results.csv` (before → after).

| Identity layers | RTS elapsed ms | Allocated MB | Peak RSS KiB |
|---:|---:|---:|---:|
| 1 | 50.2 → 10.2 | 503.8 → 30.3 | 21910 → 20012 |
| 10 | 230.2 → 20.2 | 2717.7 → 131.8 | 21914 → 20112 |
| 50 | 985.2 → 50.1 | 12557.5 → 582.9 | 22010 → 20108 |

Why the big difference between allocation and peak RSS? KMonad allocated
about 95% fewer bytes over the whole run, but it didn't need all those
bytes at once. Peak memory dropped by about 9%.

The Haskell runtime includes shutdown in the elapsed time. The numbers
cluster around 10 ms increments, so take the shorter timings as rough
estimates. I didn't measure keypress latency or memory use while typing.

## Run it yourself

I built `30b9705` with and without the `Parser.hs` change in `080ad44`
in the same Debian trixie container (GHC 9.6.6, Cabal `--enable-optimization=2`).
You'll need GNU time at `/usr/bin/time` and two threaded builds with `-rtsopts`.

Run this from the KMonad repo root so the script can find `keymap/template/us_ansi_100.kbd`:

```sh
bash /path/to/dry-run.sh /path/to/kmonad-before /path/to/kmonad-after > my-results.csv
```

Each run starts a fresh process with `+RTS -N1`. For each layer count,
the script runs both builds once to warm up, then alternates which one
goes first for the 10 measured pairs.

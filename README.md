# KMonad dry-run benchmark

Baseline: `30b9705fb56059483969624d58cad077d5c62300`. Candidate: same
revision with the local `src/KMonad/Args/Parser.hs` change. Instead of trying
each key name with Megaparsec, scan to the delimiter and look up the full
name in a shared hash map. Unknown names consume no input.

Medians from `results.csv` (before → after):

| Identity layers | RTS elapsed ms | Allocated MB | Peak RSS KiB |
|---:|---:|---:|---:|
| 1 | 50.2 → 10.2 | 503.8 → 30.3 | 21910 → 20012 |
| 10 | 230.2 → 20.2 | 2717.7 → 131.8 | 21914 → 20112 |
| 50 | 985.2 → 50.1 | 12557.5 → 582.9 | 22010 → 20108 |

Run `bash bench/dry-run.sh /path/to/baseline /path/to/candidate > results.csv`
from the repository root. Both Linux binaries were built in the same Debian
trixie container with GHC 9.6.6, Cabal `--enable-optimization=2`, threaded
RTS and `-N1` at runtime. The script uses the US ANSI template, warms each
binary once per size, then alternates order for ten measured pairs. Each
sample starts a fresh process and requires successful validation.

RTS elapsed time includes shutdown and clusters around 10 ms increments;
short timings are approximate. Allocations count cumulative heap traffic,
not simultaneous memory use. GNU time measures process peak RSS. These
fixtures emphasize explicit key names; transparent layers and aliases may
see smaller gains. No live input latency or steady-state memory was measured.

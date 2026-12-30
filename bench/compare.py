"""Compare two Linux typing executables on the same host. See feature-architecture.md."""

import argparse
import json
import re
import statistics
import subprocess
from pathlib import Path


MODES = ("simple", "unrelated", "overlap", "soak")
GESTURES = ("Ordered", "Dance", "Adjust", "KeyLock", "TapToggle", "Mirror")
FLOORS = {"rounds/s": 0.05, "bytes/round": 0.02, "p99_us": 0.15}
PAIRS = 9


def measure(binary, mode, rounds, capabilities):
    args = [str(binary.resolve()), mode, str(rounds), "500" if mode == "soak" else "0",
            "quiet", "+RTS", f"-N{capabilities}", "-T"]
    output = subprocess.check_output(args, text=True)
    if "outputs verified" not in output:
        raise ValueError("missing output verification")

    def steady(pattern):
        values = re.findall(pattern, output.partition("whole session latency:")[0])
        if len(values) != 5:
            raise ValueError(f"expected five windows for {pattern!r}: {output}")
        return statistics.median(map(float, values[1:]))

    result = {"rounds/s": steady(r"rounds/s: (\S+)"),
              "bytes/round": steady(r"allocated bytes/round: (\S+)"),
              "p99_us": steady(r"p99: (\d+) us")}
    # Older benchmark binaries only report through p99.
    if "p99.9:" in output:
        result["p999_us"] = steady(r"p99\.9: (\d+) us")
    return result


def verdict(metric, pairs):
    # Positive means worse. Use a one-microsecond denominator for sub-us samples.
    direction = -1 if metric == "rounds/s" else 1
    changes = [direction * (b - a) / max(a, 1) for a, b in pairs]
    median = statistics.median(changes)
    spread = statistics.median(abs(x - median) for x in changes)
    limit = FLOORS[metric]
    if metric == "p99_us":
        limit = max(limit, 2 / max(1, statistics.median(a for a, _ in pairs)))
    if min(changes) > limit:
        status = "regression"
    elif median > limit or spread > limit:
        status = "inconclusive"
    else:
        status = "pass"
    return status, median, limit, spread


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("baseline", type=Path)
    parser.add_argument("candidate", type=Path)
    parser.add_argument("--rounds", type=int, default=10000)
    parser.add_argument("--modes", nargs="+", choices=MODES + GESTURES, default=MODES)
    parser.add_argument("--capabilities", type=int, choices=(1, 2), default=1)
    parser.add_argument("--samples", type=Path, help="write per-run measurements as JSON lines")
    args = parser.parse_args()
    if args.rounds < 10000 or args.rounds % 100:
        parser.error("use at least 10000 rounds, in multiples of 100")
    records = []
    exit_code = 0
    for mode in args.modes:
        pairs = []
        for i in range(PAIRS):
            results = {}
            order = ["baseline", "candidate"]
            if i % 2:
                order.reverse()
            for label in order:
                results[label] = measure(getattr(args, label), mode, args.rounds, args.capabilities)
            pairs.append(results)
            records.append(dict(mode=mode, pair=i, first=order[0], **results))
        if all("p999_us" in run for pair in pairs for run in pair.values()):
            tails = [statistics.median(pair[key]["p999_us"] for pair in pairs)
                     for key in ("baseline", "candidate")]
            print(f"{mode} p99.9_us: {tails[0]:.2f} -> {tails[1]:.2f} (diagnostic)")
        for metric in FLOORS:
            values = [(p["baseline"][metric], p["candidate"][metric]) for p in pairs]
            status, delta, floor, spread = verdict(metric, values)
            base = statistics.median(a for a, _ in values)
            candidate = statistics.median(b for _, b in values)
            print(f"{mode} {metric}: {base:.2f} -> {candidate:.2f}, "
                  f"paired change (higher is worse) {delta:+.1%}, MAD {spread:.1%}, threshold {floor:.1%}: {status}",
                  flush=True)
            if status == "regression":
                exit_code = 1
            elif status == "inconclusive" and not exit_code:
                exit_code = 2
    if args.samples:
        args.samples.write_text("".join(json.dumps(row) + "\n" for row in records))
    return exit_code


if __name__ == "__main__":
    raise SystemExit(main())

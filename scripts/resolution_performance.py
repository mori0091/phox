#!/usr/bin/env python3
"""Compare real release boots and submissions in three cache modes."""
import argparse
import collections
import pathlib
import statistics
import subprocess

ROOT = pathlib.Path(__file__).resolve().parents[1]
MODES = ("off", "items", "engine")


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--samples", type=int, default=3)
    parser.add_argument("--stats", action="store_true", help="separate statistics passes")
    args = parser.parse_args()
    if args.samples < 2:
        parser.error("use at least two independent boots per mode")
    subprocess.run(["cargo", "build", "--release", "--features", "performance-tools",
                    "--bin", "resolution_performance"], cwd=ROOT, check=True)
    output = ROOT / "target" / "resolution-performance"
    output.mkdir(parents=True, exist_ok=True)
    exe = str(ROOT / "target/release/resolution_performance")
    values = collections.defaultdict(list)
    results = {}
    for sample in range(args.samples):
        modes = MODES if sample % 2 == 0 else reversed(MODES)
        for mode in modes:
            log = output / f"e65-{mode}-{sample}.log"
            with log.open("w") as stream:
                subprocess.run([exe, f"--cache={mode}"], cwd=ROOT, stdout=stream,
                               stderr=subprocess.STDOUT, check=True)
            for line in log.read_text().splitlines():
                if not line.startswith("MEASURE\t"):
                    continue
                _, label, phase, micros, *result = line.split("\t")
                key = label, phase
                if result:
                    if key in results and results[key] != result:
                        raise ValueError(f"result mismatch {key}: {results[key]} vs {result}")
                    results[key] = result
                values[mode, label, phase, sample].append(int(micros))
            print(f"{mode} sample {sample + 1} complete", flush=True)
    for label, phase in dict.fromkeys((label, phase) for _, label, phase, _ in values):
        medians = {}
        for mode in MODES:
            samples = [statistics.median(values[mode, label, phase, i]) / 1000
                       for i in range(args.samples)]
            medians[mode] = statistics.median(samples)
            print(f"{label:15} {phase:6} {mode:6} {medians[mode]:9.2f} ms "
                  f"[{min(samples):.2f},{max(samples):.2f}]")
        print(f"  engine/items: {medians['engine'] / medians['items']:.3f}")
    if args.stats:
        for mode in MODES:
            log = output / f"e65-{mode}-stats.log"
            with log.open("w") as stream:
                subprocess.run([exe, f"--cache={mode}", "--stats"], cwd=ROOT,
                               stdout=stream, stderr=subprocess.STDOUT, check=True)
            for line in log.read_text().splitlines():
                if line.startswith("CACHE\t"):
                    fields = line.split("\t")
                    counters = dict(field.split("=", 1) for field in fields[2:])
                    searches = int(counters["searches"])
                    rate = int(counters["hits"]) / searches if searches else 0
                    print(mode, line, f"hit_rate={rate:.1%}")
                elif line.startswith("SNAPSHOT\t") and any(
                    f"SNAPSHOT\t{name}\t" in line
                    for name in ("boot", "growth_0_4", "growth_1_4")
                ):
                    print(mode, line)
    print(f"Raw logs: {output}")


if __name__ == "__main__":
    main()

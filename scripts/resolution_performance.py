#!/usr/bin/env python3
"""Measure real release boots and compilation in fresh processes."""
import argparse
import collections
import pathlib
import statistics
import subprocess

ROOT = pathlib.Path(__file__).resolve().parents[1]


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--samples", type=int, default=3)
    args = parser.parse_args()
    if args.samples < 2:
        parser.error("use at least two independent boots")
    subprocess.run(["cargo", "build", "--release", "--features", "performance-tools",
                    "--bin", "resolution_performance"],
                   cwd=ROOT, check=True)
    output = ROOT / "target" / "resolution-performance"
    output.mkdir(parents=True, exist_ok=True)
    values = collections.defaultdict(list)
    results = {}
    for sample in range(args.samples):
        log = output / f"sample-{sample}.log"
        with log.open("w") as stream:
            subprocess.run([str(ROOT / "target/release/resolution_performance")],
                           cwd=ROOT, stdout=stream, stderr=subprocess.STDOUT, check=True)
        for line in log.read_text().splitlines():
            if not line.startswith("MEASURE\t"):
                continue
            _, label, phase, micros, *result = line.split("\t")
            key = label, phase
            if result:
                if key in results and results[key] != result:
                    raise ValueError(f"result mismatch {key}: {results[key]} vs {result}")
                results[key] = result
            values[label, phase, sample].append(int(micros))
        print(f"sample {sample + 1} complete", flush=True)
    for label, phase in dict.fromkeys((label, phase) for label, phase, _ in values):
        samples = [statistics.median(values[label, phase, i]) for i in range(args.samples)]
        median, low, high = statistics.median(samples), min(samples), max(samples)
        print(f"{label:15} {phase:6} {median/1000:9.2f} ms "
              f"[{low/1000:.2f},{high/1000:.2f}]")
    print(f"Raw logs: {output}")


if __name__ == "__main__":
    main()

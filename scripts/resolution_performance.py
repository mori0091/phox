#!/usr/bin/env python3
"""Measure real release boots and compilation; no indexed-regression feature."""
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
        parser.error("use at least two independent boots per mode")
    subprocess.run(["cargo", "build", "--release", "--features", "performance-probe",
                    "--example", "resolution_performance"], cwd=ROOT, check=True)
    output = ROOT / "target" / "resolution-performance"
    output.mkdir(parents=True, exist_ok=True)
    values = collections.defaultdict(list)
    results = {}
    for sample in range(args.samples):
        # Alternate order to reduce systematic warm-up and load bias.
        modes = ("legacy", "indexed") if sample % 2 == 0 else ("indexed", "legacy")
        for mode in modes:
            log = output / f"{mode}-{sample}.log"
            with log.open("w") as stream:
                subprocess.run([str(ROOT / "target/release/examples/resolution_performance"), mode],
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
                values[mode, label, phase, sample].append(int(micros))
            print(f"{mode} sample {sample + 1} complete", flush=True)
    for label, phase in dict.fromkeys((label, phase) for _, label, phase, _ in values):
        stats = []
        for mode in ("legacy", "indexed"):
            # Each independent process contributes its median for repeated runs.
            samples = [statistics.median(values[mode, label, phase, i])
                       for i in range(args.samples)]
            stats.append((statistics.median(samples), min(samples), max(samples)))
        old, new = stats
        print(f"{label:15} {phase:6} legacy {old[0]/1000:9.2f} ms "
              f"[{old[1]/1000:.2f},{old[2]/1000:.2f}]  "
              f"indexed {new[0]/1000:9.2f} ms [{new[1]/1000:.2f},{new[2]/1000:.2f}]  "
              f"{new[0]/old[0]:.2f}x")
    print(f"Raw logs: {output}")


if __name__ == "__main__":
    main()

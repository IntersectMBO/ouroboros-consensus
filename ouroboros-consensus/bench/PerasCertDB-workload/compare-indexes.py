#!/usr/bin/env python3
"""Compare workload CSVs from Data.Set and interval-index builds."""

import argparse
import csv
from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt


def read_run(path):
    with path.open(newline="", encoding="utf-8") as f:
        return list(csv.DictReader(f))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("baseline", type=Path, help="Directory of Data.Set workload CSVs")
    parser.add_argument("interval", type=Path, help="Directory of interval-index workload CSVs")
    parser.add_argument("--output", required=True)
    args = parser.parse_args()
    fig, axes = plt.subplots(1, 2, figsize=(12, 4.8), constrained_layout=True)
    colors = {"healthy": "#157a68", "temporary": "#d07824", "persistent": "#b34242"}
    for scenario, color in colors.items():
        baseline = read_run(args.baseline / f"{scenario}.csv")
        interval = read_run(args.interval / f"{scenario}.csv")
        if not baseline or [r["round"] for r in baseline] != [r["round"] for r in interval]:
            raise ValueError(f"The {scenario} runs must have matching sample rounds")
        fields = ("scenario", "volatile_certs", "pending_certs", "historical_rounds", "failed_write_attempts")
        if any(a[key] != b[key] for a, b in zip(baseline, interval) for key in fields):
            raise ValueError(f"The {scenario} runs must have matching workload state")
        x = [int(row["round"]) for row in baseline]
        old = [int(row["live_heap_bytes"]) / 1024 for row in baseline]
        new = [int(row["live_heap_bytes"]) / 1024 for row in interval]
        axes[0].plot(x, old, color=color, linestyle="--")
        axes[0].plot(x, new, color=color, label=scenario.title())
        axes[1].plot(x, [a - b for a, b in zip(old, new)], color=color, label=scenario.title())
    axes[0].set(title="Live Haskell heap", ylabel="KiB after major GC")
    axes[1].set(title="Difference: Data.Set minus intervals", ylabel="KiB")
    axes[0].text(0.02, 0.97, "dashed: Data.Set   solid: intervals", transform=axes[0].transAxes, va="top", fontsize=9)
    for ax in axes:
        ax.set_xlabel("Certificates added (rounds)")
        ax.set_xlim(left=0)
        ax.grid(alpha=0.2)
    axes[0].legend(frameon=False)
    fig.suptitle("Historical round index: retention workload", fontsize=15, fontweight="bold")
    fig.text(0.5, -0.02, "Whole-process heap, including benchmark overhead. Runs use synthetic consecutive rounds and mock certificates.", ha="center", fontsize=9)
    fig.savefig(args.output, dpi=160, bbox_inches="tight")


if __name__ == "__main__":
    main()

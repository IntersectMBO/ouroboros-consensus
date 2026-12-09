#!/usr/bin/env python3
"""Plot CSVs produced by PerasCertDB-workload; requires matplotlib."""

import argparse
import csv

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("csv", nargs="+", help="CSV files from separate workload runs")
    parser.add_argument("--output", required=True, help="Output image path")
    args = parser.parse_args()
    colors = {"Healthy": "#157a68", "TemporaryFailure": "#d07824", "PersistentFailure": "#b34242"}
    names = {"Healthy": "Healthy", "TemporaryFailure": "Temporary failure", "PersistentFailure": "Persistent failure"}
    fig, axes = plt.subplots(2, 2, figsize=(12, 8), constrained_layout=True)
    final_round = None
    for path in args.csv:
        with open(path, newline="", encoding="utf-8") as f:
            rows = list(csv.DictReader(f))
        if not rows:
            raise ValueError(f"No samples in {path}")
        scenario = rows[0]["scenario"]
        if any(row["scenario"] != scenario for row in rows):
            raise ValueError(f"Mixed scenarios in {path}")
        x = [int(row["round"]) for row in rows]
        if final_round is None:
            final_round = x[-1]
        elif x[-1] != final_round:
            raise ValueError("Workload runs must use the same number of rounds")
        color = colors[scenario]
        name = names[scenario]
        values = lambda field: [int(row[field]) for row in rows]
        axes[0, 0].plot(x, [v / 1024 for v in values("live_heap_bytes")], label=name, color=color)
        axes[0, 1].plot(x, values("volatile_certs"), color=color, linestyle="--")
        axes[0, 1].plot(x, values("pending_certs"), color=color, label=name)
        axes[1, 0].plot(x, values("historical_rounds"), color=color, label=name)
        axes[1, 1].plot(x, [v / 1024 for v in values("logical_file_bytes")], color=color, label=name)
        start, end = x[-1] / 3, 2 * x[-1] / 3
    for ax in axes.flat:
        ax.axvline(start, color="#888888", linestyle=":", linewidth=1)
        ax.axvline(end, color="#888888", linestyle=":", linewidth=1)
        ax.set_xlabel("Certificates added (rounds)")
        ax.grid(alpha=0.2)
        ax.set_xlim(left=0)
    axes[0, 0].set(title="Live Haskell heap (whole process)", ylabel="KiB after major GC")
    axes[0, 1].set(title="In-memory certificates", ylabel="Certificates")
    axes[0, 1].text(0.02, 0.97, "dashed: volatile   solid: pending", transform=axes[0, 1].transAxes, va="top", fontsize=9)
    axes[1, 0].set(title="Historical round index", ylabel="Rounds")
    axes[1, 1].set(title="Certificate files", ylabel="Logical file contents (KiB)")
    axes[0, 0].legend(frameon=False, fontsize=9)
    fig.suptitle("Peras certificate retention workload", fontsize=15, fontweight="bold")
    fig.text(0.5, -0.02, "Dotted lines: failure starts and temporary failure ends. Heap includes the benchmark runtime; file bytes exclude filesystem overhead.", ha="center", fontsize=9)
    fig.savefig(args.output, dpi=160, bbox_inches="tight")


if __name__ == "__main__":
    main()

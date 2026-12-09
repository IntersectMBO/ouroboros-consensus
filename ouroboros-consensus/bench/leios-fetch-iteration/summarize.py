#!/usr/bin/env python3
"""Summarize one or more disjoint iteration benchmark batches."""
import argparse
import csv
import hashlib
import json
from pathlib import Path
import statistics as s

HERE = Path(__file__).resolve().parent
MODES = ['BeforePR', 'Installed', 'CopiedOriginal', 'LookupOnly', 'LookupAndFilter']
METRICS = ['wall_ms', 'cpu_ms', 'gc_wall_ms', 'allocated_MiB']


def write_csv(path, rows):
    with path.open('w', newline='') as f:
        writer = csv.DictWriter(f, fieldnames=list(rows[0]), lineterminator='\n')
        writer.writeheader()
        writer.writerows(rows)


def summarize(inputs, output):
    scenarios = json.loads((HERE / 'scenarios.json').read_text())
    batches = {}
    grouped = {}
    for directory in inputs:
        metadata_path = directory / 'metadata.json'
        if metadata_path.exists():
            metadata = json.loads(metadata_path.read_text())
            if metadata['status'] != 'complete':
                raise ValueError(f'batch is incomplete: {directory}')
        with (directory / 'samples.csv').open() as f:
            rows = list(csv.DictReader(f))
        labels = {r['scenario'] for r in rows}
        if labels & batches.keys():
            raise ValueError('input batches must contain disjoint scenarios')
        for label in labels:
            batches[label] = directory.name
        for row in rows:
            key = (row['scenario'], row['mode'])
            grouped.setdefault(key, []).append(dict(run=int(row['run']), repetition=int(row['repetition']),
                                                   outcome=int(row['outcome']),
                                                   **{k: float(row[k]) for k in METRICS}))
    result = []
    table = []
    for scenario in scenarios:
        label = scenario['scenario']
        if label not in batches:
            continue
        row = dict(scenario, measurement_batch=batches[label])
        for mode in MODES:
            samples = grouped[(label, mode)]
            runs = sorted({v['run'] for v in samples})
            if runs != list(range(1, len(runs) + 1)):
                raise ValueError(f'nonconsecutive runs: {label}, {mode}')
            medians = []
            count = len([v for v in samples if v['run'] == 1])
            for run in runs:
                ss = [v for v in samples if v['run'] == run]
                if sorted(v['repetition'] for v in ss) != list(range(1, count + 1)):
                    raise ValueError(f'missing or duplicated samples: {label}, {mode}, {run}')
                medians.append({k: s.median(v[k] for v in ss) for k in METRICS})
            if len({v['outcome'] for v in samples}) != 1:
                raise ValueError(f'outcome changed: {label}, {mode}')
            wall = [v['wall_ms'] for v in medians]
            summary = dict(scenario=label, mode=mode, measurement_batch=batches[label],
                           runs=len(runs), samples=len(samples),
                           **{k: s.median(v[k] for v in medians) for k in METRICS},
                           min_run_median_ms=min(wall), max_run_median_ms=max(wall),
                           cv_pct=100*s.stdev(wall)/s.mean(wall) if len(wall) > 1 else 0,
                           min_sample_ms=min(v['wall_ms'] for v in samples),
                           max_sample_ms=max(v['wall_ms'] for v in samples),
                           over_20ms=sum(v['wall_ms'] > 20 for v in samples),
                           first5_mean_ms=s.mean(wall[:5]), last5_mean_ms=s.mean(wall[-5:]),
                           outcome=samples[0]['outcome'])
            result.append(summary)
            for k in ['wall_ms', 'allocated_MiB', 'over_20ms']:
                row[f'{mode}_{k}'] = summary[k]
        table.append(row)
    if not table or len(grouped) != len(table) * len(MODES):
        raise ValueError('unexpected scenarios or modes')
    output.mkdir(parents=True, exist_ok=True)
    write_csv(output / 'summary.csv', result)
    write_csv(output / 'table.csv', table)
    (output / 'summary.json').write_text(json.dumps(result, indent=2) + '\n')
    report = ['# LeiosFetch: one ready iteration', '',
              'Cells give milliseconds followed by allocated MiB per iteration in parentheses. '
              'Each value is the median of the within-run sample medians. '
              'All variants within a scenario were measured together. '
              'A copied-original policy control is retained in the distributions table.', '',
              '| Completed | Unfinished | Total | Age | Local body | Body offered | Closure offered | TX credit | Before PR | Unmodified PR | Lookup only | Lookup + filter |',
              '|---:|---:|---:|---|---|---|---|---|---:|---:|---:|---:|']
    for row in table:
        cells = [f'{row[k]:,}' for k in ['completed', 'unfinished', 'total']]
        cells += [row[k] for k in ['age', 'body', 'body_offered', 'closure_offered', 'tx_credit']]
        cells += [f'{row[mode+"_wall_ms"]:.3f} ({row[mode+"_allocated_MiB"]:.3f})'
                  for mode in ['BeforePR', 'Installed', 'LookupOnly', 'LookupAndFilter']]
        report.append('| ' + ' | '.join(cells) + ' |')
    report += ['', 'The benchmark excludes deliberate waiting and explicit pre/post major GC; natural GC is included. '
               'Allocation is cumulative bytes allocated, not live residency. '
               'All scenarios use 25 ordinary peers and four 4,096-byte references per EB. '
               'See the benchmark README for scope, synthetic fixtures, default-limit differences and compiler settings.', '',
               '| Scenario | Mode | Runs | Samples | Median ms | Run-median range ms | CV | Samples >20 ms | MiB | Timed GC ms | First-five mean ms | Last-five mean ms | Batch |',
               '|---|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---|']
    for r in result:
        report.append(f'| {r["scenario"]} | {r["mode"]} | {r["runs"]} | {r["samples"]} | {r["wall_ms"]:.3f} | '
                      f'{r["min_run_median_ms"]:.3f}–{r["max_run_median_ms"]:.3f} | {r["cv_pct"]:.2f}% | '
                      f'{r["over_20ms"]}/{r["samples"]} | {r["allocated_MiB"]:.3f} | {r["gc_wall_ms"]:.3f} | '
                      f'{r["first5_mean_ms"]:.3f} | {r["last5_mean_ms"]:.3f} | {r["measurement_batch"]} |')
    (output / 'SUMMARY.md').write_text('\n'.join(report) + '\n')
    manifest = []
    for p in sorted(output.rglob('*')):
        if p.is_file() and p.name != 'SHA256SUMS':
            manifest.append(f'{hashlib.sha256(p.read_bytes()).hexdigest()}  {p.relative_to(output)}')
    (output / 'SHA256SUMS').write_text('\n'.join(manifest) + '\n')
    return table


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('inputs', nargs='+', type=Path)
    parser.add_argument('--output', required=True, type=Path)
    args = parser.parse_args()
    summarize(args.inputs, args.output)

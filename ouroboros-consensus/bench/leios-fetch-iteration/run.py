#!/usr/bin/env python3
"""Build and repeat the LeiosFetch iteration comparison; Python stdlib only."""
import argparse
import csv
import datetime
import hashlib
import json
from pathlib import Path
import re
import subprocess
import sys
import tempfile
import time

from summarize import MODES, summarize

HERE = Path(__file__).resolve().parent
REPO = HERE.parent.parent.parent
TARGET = 'ouroboros-consensus:bench:leios-fetch-iteration-bench'


def capture(command, cwd=REPO):
    return subprocess.check_output(command, cwd=cwd, text=True).strip()


def local_network_project(network):
    """Use a shared local network checkout without changing cabal.project."""
    for directory in ['ouroboros-network', 'cardano-diffusion', 'network-mux']:
        if not (network / directory).is_dir():
            raise SystemExit(f'missing network package: {network / directory}')
    text = (REPO / 'cabal.project').read_text()
    pattern = r'(?m)^source-repository-package\n(?:[ \t]+[^\n]*\n|[ \t]*\n)*'
    found = [m for m in re.finditer(pattern, text) if 'ouroboros-network.git' in m.group()]
    if len(found) != 1:
        raise SystemExit('expected one network source-repository-package stanza')
    match = found[0]
    text = text[:match.start()] + text[match.end():]
    packages = '\n'.join('          ' + json.dumps(str(network / p))
                         for p in ['ouroboros-network', 'cardano-diffusion', 'network-mux'])
    if text.count('packages: .\n') != 1:
        raise SystemExit('expected one root packages stanza')
    text = text.replace('packages: .\n', 'packages: .\n' + packages + '\n', 1)
    with tempfile.NamedTemporaryFile(mode='w', prefix='cabal.project.leios-fetch-',
                                     suffix='.local', dir=REPO, delete=False) as f:
        f.write(text)
        return Path(f.name)


def main():
    scenarios = json.loads((HERE / 'scenarios.json').read_text())
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--runs', type=int, default=30)
    parser.add_argument('--samples', type=int, default=3)
    parser.add_argument('--scenario', action='append', choices=[s['scenario'] for s in scenarios])
    parser.add_argument('--output', type=Path)
    parser.add_argument('--binary', type=Path, help='use an already-built executable')
    project = parser.add_mutually_exclusive_group()
    project.add_argument('--network', type=Path, help='local ouroboros-network checkout')
    project.add_argument('--project-file', type=Path, help='existing Cabal project file')
    parser.add_argument('--builddir', type=Path, default=REPO / 'dist-newstyle-leios-fetch-iteration')
    parser.add_argument('--offline', action='store_true', help='Cabal dependencies must already be cached')
    args = parser.parse_args()
    if args.runs < 1 or args.samples < 1 or args.samples % 2 != 1:
        parser.error('runs must be positive and samples must be a positive odd number')
    if args.scenario:
        scenarios = [s for s in scenarios if s['scenario'] in args.scenario]
    stamp = datetime.datetime.now(datetime.timezone.utc).strftime('%Y%m%dT%H%M%SZ')
    output = (args.output or HERE / 'runs' / stamp).resolve()
    output.mkdir(parents=True, exist_ok=False)
    generated_project = None
    metadata = dict(status='building', runs=args.runs, samples=args.samples,
                    scenarios=[s['scenario'] for s in scenarios],
                    consensus_commit=capture(['git', 'rev-parse', 'HEAD']),
                    consensus_dirty=bool(capture(['git', 'status', '--porcelain'])),
                    started_utc=stamp, rts=['-T', '-N1'],
                    source_sha256={str(p.relative_to(HERE)): hashlib.sha256(p.read_bytes()).hexdigest()
                                   for p in sorted(HERE.rglob('*.hs'))},
                    runtime_seconds=None)
    environment = {}
    for name, path in [('cpu_governor', '/sys/devices/system/cpu/cpu0/cpufreq/scaling_governor'),
                       ('intel_no_turbo', '/sys/devices/system/cpu/intel_pstate/no_turbo')]:
        if Path(path).exists():
            environment[name] = Path(path).read_text().strip()
    metadata['environment'] = environment

    def save():
        (output / 'metadata.json').write_text(json.dumps(metadata, indent=2) + '\n')

    save()
    try:
        subprocess.run([sys.executable, str(HERE / 'generate-prototypes.py'), '--check'], check=True)
        if args.binary:
            binary = args.binary.resolve()
        else:
            if args.network:
                network = args.network.resolve()
                generated_project = local_network_project(network)
                project_file = generated_project
                metadata['network_commit'] = capture(['git', 'rev-parse', 'HEAD'], cwd=network)
                metadata['network_dirty'] = bool(capture(['git', 'status', '--porcelain'], cwd=network))
            else:
                project_file = (args.project_file or REPO / 'cabal.project').resolve()
            flags = ['--project-file=' + str(project_file), '--builddir=' + str(args.builddir.resolve()),
                     '--enable-optimization=1']
            command = (['cabal', 'build', TARGET] + flags
                       + ['--build-summary=' + str(output / 'build-summary.log')]
                       + (['--offline'] if args.offline else []))
            metadata['build_command'] = command
            metadata['cabal_version'] = capture(['cabal', '--numeric-version'])
            metadata['ghc_version'] = capture(['ghc', '--numeric-version'])
            save()
            print('Building; log: ' + str(output / 'build.log'), flush=True)
            with (output / 'build.log').open('w') as log:
                subprocess.run(command, cwd=REPO, stdout=log, stderr=subprocess.STDOUT, check=True)
            binary = Path(capture(['cabal', 'list-bin', TARGET] + flags))
        metadata['binary_sha256'] = hashlib.sha256(binary.read_bytes()).hexdigest()
        listed = capture([str(binary), '--list']).splitlines()
        if listed != [s['scenario'] for s in json.loads((HERE / 'scenarios.json').read_text())]:
            raise RuntimeError('scenario metadata does not match executable')
        with (output / 'extra-equivalence.log').open('w') as log:
            subprocess.run([str(binary), '--check', '+RTS', '-T', '-N1', '-RTS'],
                           stdout=log, stderr=log, check=True)
        metadata['status'] = 'running'
        save()
        started = time.monotonic()
        print('Results: ' + str(output), flush=True)
        fields = ['scenario', 'mode', 'run', 'repetition', 'outcome',
                  'wall_ms', 'cpu_ms', 'gc_wall_ms', 'allocated_MiB']
        with (output / 'samples.csv').open('w', newline='') as samples_file:
            writer = csv.DictWriter(samples_file, fieldnames=fields, lineterminator='\n')
            writer.writeheader()
            for run in range(1, args.runs + 1):
                tick = time.monotonic()
                directory = output / f'run-{run:02d}'
                directory.mkdir()
                ordered = scenarios if run % 2 else list(reversed(scenarios))
                for scenario in ordered:
                    label = scenario['scenario']
                    stem = directory / label
                    command = [str(binary), label, str(args.samples), str(run), '+RTS', '-T', '-N1', '-RTS']
                    with stem.with_suffix('.csv').open('w') as out, stem.with_suffix('.log').open('w') as log:
                        subprocess.run(command, stdout=out, stderr=log, check=True)
                    if stem.with_suffix('.log').read_text().count('equivalence_passed,') != 1:
                        raise RuntimeError(f'missing equivalence check: {label}')
                    with stem.with_suffix('.csv').open() as f:
                        rows = list(csv.DictReader(f))
                    if len(rows) != len(MODES) * args.samples:
                        raise RuntimeError(f'unexpected sample count: {label}')
                    for mode in MODES:
                        indices = sorted(int(r['repetition']) for r in rows if r['mode'] == mode)
                        if indices != list(range(1, args.samples + 1)):
                            raise RuntimeError(f'invalid sample indices: {label}, {mode}')
                    writer.writerows(dict(run=run, **r) for r in rows)
                    samples_file.flush()
                print(f'Completed {run}/{args.runs}: {time.monotonic()-tick:.3f}s', flush=True)
        metadata.update(status='complete', runtime_seconds=time.monotonic() - started)
        save()
        summarize([output], output)
        print('Summary: ' + str(output / 'SUMMARY.md'), flush=True)
    except BaseException:
        metadata['status'] = 'failed'
        save()
        raise
    finally:
        if generated_project is not None:
            generated_project.unlink()


if __name__ == '__main__':
    main()

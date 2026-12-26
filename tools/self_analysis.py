"""Report Flint's coverage of its own Fortran sources."""
from collections import Counter
import json
from pathlib import Path
import resource
import subprocess
import sys
from time import perf_counter


def main(cli):
    start = perf_counter()
    sources = ['--cpp', '--openmp', 'src/']
    subprocess.run([cli, 'index', *sources], check=True)

    def records(*options):
        with subprocess.Popen([cli, 'tag', *options, *sources],
                              stdout=subprocess.PIPE, encoding='utf-8') as proc:
            for line in proc.stdout:
                yield json.loads(line)
        if proc.returncode:
            raise subprocess.CalledProcessError(proc.returncode, proc.args)

    status, reasons = Counter(), Counter()
    report = Path(cli).parent / 'self-assignments.jsonl'
    with report.open('w', encoding='utf-8') as out:
        for row in records('--assignments'):
            print(json.dumps(row), file=out)
            key = 'pointer' if row.get('pointer') else row['status']
            status[key] += 1
            if key == 'unknown':
                reasons[row.get('reason', 'unspecified')] += 1

    ordinary = sum(status.values()) - status['pointer']
    print(f'\nOrdinary assignments: {ordinary:,}')
    for key in ('valid', 'invalid', 'unknown', 'unchecked'):
        print(f'  {key:12} {status[key]:8,}')
    if ordinary:
        print(f"  Valid share: {status['valid'] / ordinary:.1%}")
    print(f"Pointer assignments (separate): {status['pointer']:,}")
    print('Unknown by reason:', dict(reasons.most_common()))
    print(f'Assignment locations: {report}')

    ambiguous, access_gaps = Counter(), Counter()
    for row in records('--dependencies', '--json'):
        for access in row['accesses']:
            reason = access.get('reason')
            if reason:
                access_gaps[reason] += 1
            if reason == 'ambiguous_reference':
                ambiguous[access['name'].lower()] += 1
    print('\nAccesses by uncertainty reason:', dict(access_gaps.most_common()))
    print('Most frequent ambiguous names:', dict(ambiguous.most_common(10)))
    print(f'Elapsed: {perf_counter() - start:.2f} s')
    if sys.platform.startswith('linux'):
        peak = resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss
        print(f'Peak Flint RSS: {peak / 1024:.1f} MiB')


if __name__ == '__main__':
    main(sys.argv[1])

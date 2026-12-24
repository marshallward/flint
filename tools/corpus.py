"""Compare native expression coverage and compact-tree cost across sample trees."""
import argparse
from collections import Counter, defaultdict
import json
from pathlib import Path
import os
import shutil
from statistics import median
import subprocess
import sys
import tempfile
import time


def prepare(source, work, *, quiet=False):
    # stdlib's generator removes old temp/ directories. Never run it on
    # the checkout itself. No build, downloads or dependency installation.
    root = Path(work, 'stdlib')
    root.mkdir()
    for name in ('config', 'include', 'src', 'test', 'example'):
        shutil.copytree(source / name, root / name, ignore=shutil.ignore_patterns('temp', '__pycache__'))
    shutil.copyfile(source / 'VERSION', root / 'VERSION')
    subprocess.run([sys.executable, 'config/fypp_deployment.py', '--maxrank', '4', '--njob', '1'],
                   cwd=root, check=True, stdout=sys.stderr if quiet else None)
    return root


def survey(cli, name, flags, runs):
    # Compact output can contain physical newlines inside an unread token.
    # Count structured records; retain the compact command for timings.
    cmd = [cli, 'tag', '--tree', '--json', *flags]
    total = unsupported = 0
    with subprocess.Popen(cmd, stdout=subprocess.PIPE) as process:
        for row in map(json.loads, process.stdout):
            total += len(row['expressions'])
            unsupported += sum(expr['parse'] != 'complete' for expr in row['expressions'])
        if process.wait():
            raise subprocess.CalledProcessError(process.returncode, cmd)
    if not total:
        raise SystemExit(f'{name}: empty corpus')
    cmd = [cli, 'tag', '--tree', '--compact', *flags]
    times, memory = [], []
    for _ in range(runs):
        start = time.monotonic()
        with subprocess.Popen(cmd, stdout=subprocess.DEVNULL) as process:
            if hasattr(os, 'wait4'):
                _, status, usage = os.wait4(process.pid, 0)
                process.returncode = os.waitstatus_to_exitcode(status)
                memory.append(usage.ru_maxrss / (1048576 if sys.platform == 'darwin' else 1024))
            if process.wait():
                raise subprocess.CalledProcessError(process.returncode, cmd)
        times.append(1000 * (time.monotonic() - start))
    print(f'{name:16} regions={total:7} unread={unsupported:4}',
          f'median={median(times):7.1f} ms' if times else '',
          f'RSS={median(memory):5.1f} MiB' if memory else '', flush=True)


def semantic_counts(records):
    """Count statements, extracted regions and typed roots in separate populations."""
    files = set()
    counts = defaultdict(Counter)
    examples = {}
    for row in records:
        files.add(row['path'])
        coverage = row['expression_coverage']
        counts['statements'][coverage] += 1
        if coverage != 'complete':
            counts[coverage + '_statements'][row['kind']] += 1
        for expr in row['expressions']:
            status = expr['parse']
            counts['regions'][status] += 1
            if status != 'complete':
                counts['unread_roles'][expr['role']] += 1
                counts['unread_statements'][row['kind']] += 1
                examples.setdefault('parse:' + expr['role'], [row['path'], row['line']])
                continue

            tree = expr['tree']
            nodes = tree['nodes']
            root = nodes[tree['root'] - 1]
            for node in nodes:
                if node['kind'] == 'reference':
                    counts['references'][node['binding']] += 1
            fact = root.get('type', {})
            category = fact.get('category', 'absent')
            counts['categories'][category] += 1
            if 'rank' not in fact:
                counts['missing_rank'][category] += 1
            if category not in ('unknown', 'absent', 'derived') and 'kind' not in fact:
                counts['missing_kind'][category] += 1
            if category != 'unknown':
                continue

            kind = root['kind']
            counts['unknown_roots'][kind] += 1
            counts['unknown_roles'][expr['role']] += 1
            examples.setdefault('unknown:' + kind, [row['path'], row['line']])
            # One vote per spelling per unknown root, even when it occurs
            # twice. A nested reference is a lead, not a proven cause.
            seen = set()
            for node in nodes:
                if node.get('binding') != 'unresolved':
                    continue
                base = nodes[node['children'][0] - 1]
                if base['kind'] == 'name':
                    spelling = expr['tokens'][base['token'] - expr['first']].lower()
                    if spelling not in seen:
                        counts['top_containing_unresolved'][spelling] += 1
                        seen.add(spelling)
            # A parenthesized final part may be a subscript or a call.
            # Report its syntax without claiming a dispatch target.
            if kind == 'component':
                part = nodes[root['children'][-1] - 1]
                counts['unknown_final_parts'][part['kind']] += 1
            elif kind == 'reference':
                counts['unknown_references'][root['binding']] += 1
                part = nodes[root['children'][0] - 1]
            elif kind == 'name':
                part = root
            else:
                continue
            if kind != 'reference' or part['kind'] == 'name':
                group = root.get('binding', kind)
                offset = part['first'] - expr['first']
                counts['top_' + group][expr['tokens'][offset].lower()] += 1

    report = {'files': len(files), 'examples': examples}
    for key, counter in counts.items():
        report[key] = dict(counter.most_common(10 if key.startswith('top_') else None))
    return report


def semantic_survey(cli, name, flags, root=None):
    cmd = [cli, 'tag', '--types', '--json', *flags]
    with subprocess.Popen(cmd, stdout=subprocess.PIPE) as process:
        report = semantic_counts(map(json.loads, process.stdout))
        if process.wait():
            raise subprocess.CalledProcessError(process.returncode, cmd)
    if not report['files']:
        raise SystemExit(f'{name}: empty corpus')
    if root:
        for location in report['examples'].values():
            location[0] = str(Path(location[0]).relative_to(root))
    print(json.dumps({'corpus': name, **report}), flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--cli', default='build/flint')
    parser.add_argument('--runs', type=int, default=3, help='timed runs after coverage (0 for coverage only)')
    parser.add_argument('--stdlib', type=Path, help='existing generated stdlib tree with src, test, example and include')
    parser.add_argument('--corpus', action='append', choices=['mom6','lapack','lfortran','stdlib','flint'])
    parser.add_argument('--semantic', action='store_true',
                        help='stream tag --types --json and emit one coverage summary per corpus instead of timings')
    args = parser.parse_args()
    if args.runs < 0:
        parser.error('--runs must be nonnegative')
    cases = {
        'mom6': ['-Isamples/mom6/src/framework', '-Isamples/mom6/config_src/memory/dynamic_symmetric',
                 '--exclude', 'samples/mom6/src/parameterizations/CVmix', 'samples/mom6/src'],
        'lapack': ['samples/lapack/SRC'],
        'lfortran': ['--no-standard', '--exclude', 'samples/integration_tests/lapack_02.f90',
                     '--exclude', 'samples/integration_tests/fixed_form_empty_01.f90', 'samples/integration_tests'],
    }
    def run(name, flags, root=None):
        if args.semantic:
            semantic_survey(args.cli, name, flags, root)
        else:
            survey(args.cli, name, flags, args.runs)

    defaults = [*cases, 'stdlib']
    cases['flint'] = ['src']
    if args.semantic:
        defaults.append('flint')
    for name in args.corpus or defaults:
        if name != 'stdlib':
            run(name, cases[name])
            continue
        with tempfile.TemporaryDirectory(prefix='flint-stdlib-') as work:
            root = args.stdlib or prepare(Path('samples/stdlib'), work, quiet=args.semantic)
            if not any((root / 'src').rglob('temp/*.[fF]90')):
                parser.error('expected generated stdlib Fortran in src/**/temp/')
            for folder in ('src', 'test', 'example'):
                run('stdlib/' + folder, ['-I' + str(root / 'include'), root / folder], root)


if __name__ == '__main__':
    main()

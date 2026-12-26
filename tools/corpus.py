"""Measure native expression coverage and compact-tree cost on local or external projects."""
import argparse
from collections import Counter, defaultdict
import json
from pathlib import Path
import os
import re
import shutil
from statistics import median
import subprocess
import sys
import tempfile
import time


def lfortran_cases(root):
    """Use the integration suite's source forms, including fixed .f90 files."""
    manifest = (root / 'CMakeLists.txt').read_text()
    groups = defaultdict(set)
    excluded = set(root.glob('template_*.[fF]90'))
    excluded.update(p for p in root.glob('infer_walrus_*.[fF]90') if not p.stem.endswith('_oracle'))
    for name, args in re.findall(r'RUN\(NAME\s+(\w+)\b([^)]*)\)', manifest):
        flags = args.split()
        if '--fixed-form' not in flags:
            continue
        width = next((s.split('=')[1] for s in flags if s.startswith('--fixed-line-length=')), '72')
        key = ('0' if width == 'none' else width, '--cpp' in flags)
        groups[key].add(root / (name + '.f90'))
        groups[key].update(root / f for f in re.findall(r'\b[\w./-]+\.[fF]90\b', args))
    for files in groups.values():
        excluded.update(files)
    free = ['--no-standard', '--openmp']
    for path in sorted(excluded):
        free.extend(['--exclude', path])
    yield 'lfortran', [*free, root]
    for (width, cpp), files in sorted(groups.items()):
        flags = ['--no-standard', '--fixed-form', '--fixed-line-length', width]
        if cpp:
            flags.append('--cpp')
        yield f'lfortran/fixed-{width}' + ('-cpp' if cpp else ''), [*flags, *sorted(files)]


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

    def arguments(site, family):
        status = site.get('argument_status')
        if not status:
            return
        counts[family + '_arguments' if family else 'argument_status'][status] += 1
        if 'argument_reason' in site:
            prefix = family or 'argument'
            reason = site['argument_reason']
            counts[prefix + '_reasons'][reason] += 1
            counts[prefix + '_' + status + '_reasons'][reason] += 1

    for row in records:
        files.add(row['path'])
        if 'dependency_path' in row:
            counts['dependency_bindings'][row['dependency_path']] += 1
        coverage = row['expression_coverage']
        counts['statements'][coverage] += 1
        arguments(row, 'subroutine')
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
                if 'dependency_path' in node:
                    counts['dependency_bindings'][node['dependency_path']] += 1
                if node['kind'] == 'reference':
                    counts['references'][node['binding']] += 1
                    arguments(node, 'function' if node['binding'] == 'procedure' else '')
            fact = root.get('type', {})
            category = fact.get('category', 'absent')
            counts['categories'][category] += 1
            if 'rank' not in fact:
                counts['missing_rank'][category] += 1
            if category not in ('unknown', 'absent', 'derived') and 'kind' not in fact:
                counts['missing_kind'][category] += 1
            if category not in ('unknown', 'absent', 'derived') and 'kind_value' not in fact:
                counts['missing_kind_value'][category] += 1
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
    cmd = [cli, 'tag', '--kind-values', *flags]
    with subprocess.Popen(cmd, stdout=subprocess.PIPE) as process:
        report = semantic_counts(map(json.loads, process.stdout))
        if process.wait():
            raise subprocess.CalledProcessError(process.returncode, cmd)
    if not report['files']:
        raise SystemExit(f'{name}: empty corpus')
    if root:
        for location in report['examples'].values():
            location[0] = str(Path(location[0]).relative_to(root))
        if 'dependency_bindings' in report:
            report['dependency_bindings'] = {str(Path(p).relative_to(root)): n
                                             for p, n in report['dependency_bindings'].items()}
    print(json.dumps({'corpus': name, **report}), flush=True)


def assignment_survey(cli, name, flags, root, details):
    cmd = [cli, 'tag', '--assignments', *flags]
    counts, reasons, examples = Counter(), Counter(), {}
    specifics = pointers = 0
    with subprocess.Popen(cmd, stdout=subprocess.PIPE) as process:
        for row in map(json.loads, process.stdout):
            if root:
                row['path'] = str(Path(row['path']).relative_to(root))
            status = row['status']
            counts[status] += 1
            pointers += int(row.get('pointer', False))
            specifics += int('local_subroutine' in row or 'project_subroutine' in row)
            if 'reason' in row:
                key = status + ':' + row['reason']
                reasons[key] += 1
                examples.setdefault(key, [row['path'], row['line']])
            if details:
                print(json.dumps({'corpus': name, **row}), file=details)
        if process.wait():
            raise subprocess.CalledProcessError(process.returncode, cmd)
    if not counts:
        raise SystemExit(f'{name}: no assignment candidates')
    print(json.dumps(dict(corpus=name, candidates=sum(counts.values()), status=counts,
                          specifics=specifics, pointers=pointers, reasons=reasons, examples=examples)), flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--cli', default='build/flint')
    parser.add_argument('--runs', type=int, default=3, help='timed runs after coverage (0 for coverage only)')
    parser.add_argument('--stdlib', type=Path, help='existing generated stdlib tree with src, test, example and include')
    selection = parser.add_mutually_exclusive_group()
    selection.add_argument('--corpus', action='append',
                           choices=['stations', 'flint', 'mom6', 'lapack', 'lfortran', 'stdlib'],
                           help='repeat to select projects (default: stations and flint)')
    selection.add_argument('--review', action='store_true',
                           help='use the historical external benchmark set, plus Flint for analysis')
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument('--semantic', action='store_true',
                        help='stream tag --kind-values and emit one coverage summary per corpus instead of timings')
    mode.add_argument('--assignments', action='store_true', help='summarize assignment status and reasons')
    parser.add_argument('--details', type=argparse.FileType('w'), help='save assignment sites as JSON lines')
    parser.add_argument('--linked', action='store_true',
                        help='include MOM6 configuration and selected FMS sources, and stdlib providers')
    args = parser.parse_args()
    if args.runs < 0:
        parser.error('--runs must be nonnegative')
    if args.details and not args.assignments:
        parser.error('--details requires --assignments')
    analysis = args.semantic or args.assignments
    if args.linked and not analysis:
        parser.error('--linked requires --semantic or --assignments')
    cases = {
        'mom6': ['-Isamples/mom6/src/framework', '-Isamples/mom6/config_src/memory/dynamic_symmetric',
                 '--exclude', 'samples/mom6/src/parameterizations/CVmix', 'samples/mom6/src'],
        'lapack': ['samples/lapack/SRC'],
    }
    if args.linked:
        # Keep the population of reported files the same as the isolated run.
        cases['mom6'].extend(['-Isamples/fms/include', '-Isamples/fms/mpp/include'])
        for path in ('mom6/config_src/external', 'mom6/config_src/infra/FMS2',
                     'fms/time_manager/time_manager.F90', 'fms/mpp/mpp.F90', 'fms/platform/platform.F90'):
            cases['mom6'].extend(['--dependency', Path('samples', path)])

    def run(name, flags, root=None):
        if analysis:
            if args.linked and '--dependency' in flags:
                name += '/linked'
            if args.assignments:
                assignment_survey(args.cli, name, flags, root, args.details)
            else:
                semantic_survey(args.cli, name, flags, root)
        else:
            survey(args.cli, name, flags, args.runs)

    defaults = ['stations', 'flint']
    if args.review:
        defaults = [*cases, 'lfortran', 'stdlib']
        if analysis:
            defaults.append('flint')
    elif args.linked:
        defaults = ['mom6', 'stdlib']
    elif args.stdlib:
        defaults = ['stdlib']
    cases['flint'] = ['src']
    cases['stations'] = ['tests/corpus/stations']
    for name in args.corpus or defaults:
        if name == 'lfortran':
            for group, flags in lfortran_cases(Path('samples/integration_tests')):
                run(group, flags)
            continue
        if name != 'stdlib':
            run(name, cases[name])
            continue
        with tempfile.TemporaryDirectory(prefix='flint-stdlib-') as work:
            root = args.stdlib or prepare(Path('samples/stdlib'), work, quiet=analysis)
            if not any((root / 'src').rglob('temp/*.[fF]90')):
                parser.error('expected generated stdlib Fortran in src/**/temp/')
            for folder in ('src', 'test', 'example'):
                flags = ['-I' + str(root / 'include'), root / folder]
                if args.linked and folder != 'src':
                    flags.extend(['--dependency', root / 'src'])
                run('stdlib/' + folder, flags, root)


if __name__ == '__main__':
    main()

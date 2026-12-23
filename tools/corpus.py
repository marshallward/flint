"""Compare native expression coverage and compact-tree cost across sample trees."""
import argparse
from pathlib import Path
import os
import shutil
from statistics import median
import subprocess
import sys
import tempfile
import time


def prepare(source, work):
    # stdlib's generator removes old temp/ directories. Never run it on
    # the checkout itself. No build, downloads or dependency installation.
    root = Path(work, 'stdlib')
    root.mkdir()
    for name in ('config', 'include', 'src', 'test', 'example'):
        shutil.copytree(source / name, root / name, ignore=shutil.ignore_patterns('temp', '__pycache__'))
    shutil.copyfile(source / 'VERSION', root / 'VERSION')
    subprocess.run([sys.executable, 'config/fypp_deployment.py', '--maxrank', '4', '--njob', '1'],
                   cwd=root, check=True)
    return root


def survey(cli, name, flags, runs):
    cmd = [cli, 'tag', '--tree', '--compact', *flags]
    total = unsupported = 0
    with subprocess.Popen(cmd, stdout=subprocess.PIPE) as process:
        for line in process.stdout:
            total += 1
            unsupported += b': [unsupported] ' in line or b': [depth_limit] ' in line
        if process.wait():
            raise subprocess.CalledProcessError(process.returncode, cmd)
    if not total:
        raise SystemExit(f'{name}: empty corpus')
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


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--cli', default='build/flint')
    parser.add_argument('--runs', type=int, default=3, help='timed runs after coverage (0 for coverage only)')
    parser.add_argument('--stdlib', type=Path, help='existing generated stdlib tree with src, test, example and include')
    parser.add_argument('--corpus', action='append', choices=['mom6','lapack','lfortran','stdlib'])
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
    for name in args.corpus or [*cases, 'stdlib']:
        if name != 'stdlib':
            survey(args.cli, name, cases[name], args.runs)
            continue
        with tempfile.TemporaryDirectory(prefix='flint-stdlib-') as work:
            root = args.stdlib or prepare(Path('samples/stdlib'), work)
            if not any((root / 'src').rglob('temp/*.[fF]90')):
                parser.error('expected generated stdlib Fortran in src/**/temp/')
            for folder in ('src', 'test', 'example'):
                survey(args.cli, 'stdlib/' + folder, ['-I' + str(root / 'include'), root / folder], args.runs)


if __name__ == '__main__':
    main()

"""Reproduce the MOM6 performance table from the repository root."""
import gc
import os
from pathlib import Path
from statistics import median
import subprocess
import sys
from time import perf_counter

from fast import Project, native
from generate_states import HERE, Scanner
import flint


def measure(label, task, repeats=7):
    timings = []
    for i in range(repeats+1):
        gc.collect()
        start = perf_counter()
        value = task()
        elapsed = perf_counter()-start
        del value
        if i:
            timings.append(elapsed*1000)
    print(f'{label}: {median(timings):.3f} ms ({min(timings):.3f}–{max(timings):.3f})',
          flush=True)


def main():
    root = Path('samples/mom6/src')
    inc = ['samples/mom6/config_src/memory/dynamic_symmetric']
    paths = sorted(root.rglob('*.[fF]90'))
    lines = [p.read_text().splitlines(keepends=True) for p in paths]
    print(len(paths), 'files,', sum(map(len, lines)), 'physical lines,',
          sum(p.stat().st_size for p in paths), 'bytes', flush=True)

    def scan():
        for source in lines:
            scanner = Scanner()
            for line in source:
                scanner.parse(line)

    measure('Python scan', scan)
    del lines
    for threads in ('1', '6'):
        env = dict(os.environ, OMP_NUM_THREADS=threads, OMP_DYNAMIC='FALSE')
        print('Threads:', threads, flush=True)
        subprocess.run([sys.executable, HERE / 'bulk.py', root], env=env, check=True)
        measure('Standalone raw CLI', lambda: subprocess.run(
            ['build/fortran/flint', *paths], env=env, capture_output=True, check=True))
    native()
    measure('Hybrid index', lambda: Project(root, inc))
    project = Project(root, inc)
    unit = next(u for u in project.units if u.name.lower() == 'initialize_mom')
    decl, = project.names('param_file', within=unit, role='declaration')
    print(len(list(project.references(decl))), 'references')
    measure('References', lambda: list(project.references(decl)))
    measure('Rename preview', lambda: list(project.rename_diff(decl, 'input_params')))
    del project, unit, decl
    measure('Python full parse', lambda: flint.parse(str(root), includes=inc), repeats=3)


if __name__ == '__main__':
    main()

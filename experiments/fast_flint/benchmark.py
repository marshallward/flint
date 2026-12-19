"""Run from the checkout: python experiments/fast_flint/benchmark.py samples/cvmix"""
import importlib.util
from pathlib import Path
from statistics import median
import subprocess
import sys
import sysconfig
from tempfile import TemporaryDirectory
from timeit import repeat

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parents[1] / 'fortran'))
from generate_states import write_states
import flint
from flint.scanner import Scanner


def build(directory):
    write_states(directory)
    lib = directory / ('_fast_flint' + sysconfig.get_config_var('EXT_SUFFIX'))
    subprocess.run(['gfortran', '-O3', '-fPIC', '-shared', '-I.', '-I', sysconfig.get_path('include'),
                    HERE / 'scan.f90', HERE / 'bridge.c', '-o', lib], cwd=directory, check=True)
    spec = importlib.util.spec_from_file_location('_fast_flint', lib)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module.split


def main(root):
    with TemporaryDirectory() as tmp:
        split = build(Path(tmp))
    reference = Scanner._parse_line

    def hybrid(self, line):
        if not self.delim:
            tokens = split(line)
            if tokens is not None:
                return tokens
        return reference(self, line)

    files = []
    for source in flint.parse(root).sources:
        with open(source.path, encoding='utf8', errors='replace', newline='') as stream:
            files.append(stream.readlines())

    def scan():
        for lines in files:
            scanner = Scanner()
            for line in lines:
                scanner.parse(line)

    try:
        Scanner._parse_line = hybrid
        for lines in files:
            slow, fast = Scanner(), Scanner()
            slow._parse_line = reference.__get__(slow)
            for line in lines:
                if slow.parse(line) != fast.parse(line) or slow.delim != fast.delim:
                    raise AssertionError(line)
        print(len(files), 'files,', sum(map(len, files)), 'lines matched')
        for method in (reference, hybrid):
            Scanner._parse_line = method
            for task in (scan, lambda: flint.parse(root)):
                seconds = median(repeat(task, number=1, repeat=5))
                print(method.__name__, 'scan' if task is scan else 'project', f'{seconds:.4f}s')
    finally:
        Scanner._parse_line = reference


if __name__ == '__main__':
    main(sys.argv[1])

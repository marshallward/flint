"""Verify and time a fresh native scan of preloaded Fortran source files."""
from array import array
import argparse
import ctypes as ct
import os
from pathlib import Path
import shlex
from statistics import median
import subprocess
from tempfile import TemporaryDirectory
from timeit import repeat

from generate_states import HERE, Scanner


def compiler(*, scanner=False, check=False):
    fc = shlex.split(os.environ.get('FC', 'gfortran'))
    intel = any(Path(arg).name == 'ifx' for arg in fc)
    if not scanner:
        return fc + (['-stand', 'f18'] if intel else ['-std=f2018'])
    checks = ['-check', 'bounds,pointers'] if intel else ['-fcheck=all']
    flags = ['-g', '-O0', *checks] if check else ['-O3']
    return [*fc, *flags, '-qopenmp' if intel else '-fopenmp']


def build(directory, check):
    lib = directory / 'bulk.so'
    subprocess.run([*compiler(scanner=True, check=check), '-fPIC', '-shared', '-I.',
                    HERE.parent / 'src/lexical/bulk.f90', '-o', lib], cwd=directory, check=True)
    library = ct.CDLL(str(lib))
    scan = library.scan_files
    scan.restype = None
    scan.argtypes = [ct.c_int, ct.POINTER(ct.c_char_p), ct.POINTER(ct.c_int),
                     ct.POINTER(ct.c_void_p), ct.POINTER(ct.c_int)]
    return library


def verify(path, data, output, count):
    if count < 0:
        raise ValueError(f'{path}: scanner error at byte {-count}')
    scanner = Scanner()
    pos = 0
    expected = array('i')
    for line in data.splitlines(keepends=True):
        for token in scanner.parse(line.decode()):
            pos += len(token.encode())
            expected.append(pos)
    actual = array('i')
    actual.frombytes(memoryview(output)[:count].tobytes())
    if actual != expected:
        idx = next((i for i, pair in enumerate(zip(actual, expected))
                    if pair[0] != pair[1]), min(count, len(expected)))
        raise AssertionError(f'{path}: lexeme {idx}: {actual[idx:idx+3]} != {expected[idx:idx+3]}')


def main(root, check):
    paths = sorted(root.rglob('*.[fF]90'))
    n = len(paths)
    if not n:
        raise ValueError(f'No Fortran sources in {root}')
    data = [path.read_bytes() for path in paths]
    buffers = (ct.c_char_p * n)(*data)
    sizes = (ct.c_int * n)(*map(len, data))
    storage = [(ct.c_int * (2*size+1))() for size in sizes]
    outputs = (ct.c_void_p * n)(*map(ct.addressof, storage))
    counts = (ct.c_int * n)()
    with TemporaryDirectory() as tmp:
        scan = build(Path(tmp), check).scan_files

    def run():
        scan(n, buffers, sizes, outputs, counts)

    run()
    for args in zip(paths, data, storage, counts):
        verify(*args)
    print(f'{n} files, {sum(sizes):,} bytes, {sum(counts):,} lexemes matched')
    if not check:
        elapsed = median(repeat(run, number=1, repeat=11))
        print(f'Native scan: {elapsed*1000:.2f} ms, {sum(sizes)/elapsed/1e6:.1f} MB/s')


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('root', type=Path)
    parser.add_argument('--check', action='store_true', help='enable Fortran runtime checks')
    main(**vars(parser.parse_args()))

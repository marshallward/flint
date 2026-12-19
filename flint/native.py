"""Optional Fortran scanner for the source-preserving Python lexer."""
import ctypes as ct
from functools import cache
import os
from pathlib import Path
import re

from flint.scanner import Scanner


@cache
def load_scanner():
    default = Path(__file__).resolve().parents[1] / 'build/fortran/libflint_scan.so'
    path = os.environ.get('FLINT_SCAN_LIBRARY', default)
    try:
        scan = ct.CDLL(str(path)).scan_source
    except (OSError, AttributeError) as exc:
        raise ValueError('Build the native scanner with "make -C fortran" or set '
                         f'FLINT_SCAN_LIBRARY to libflint_scan.so: {exc}') from exc
    scan.argtypes = [ct.c_int, ct.c_char_p, ct.POINTER(ct.c_int)]
    scan.restype = ct.c_int
    return scan


def file_scanner(stream, standard):
    """Scan once per file, then hand the lexer original spellings line by line."""
    scan = load_scanner()
    data = stream.read().encode('utf8')
    stream.seek(0)
    # Multiline #defines consume physical lines outside the main scanner.
    # Preserve the Python scanner's diagnostics and unsupported input handling.
    if (len(data) > 2**30-1 or b'\r' in data or data.startswith(b'\xef\xbb\xbf')
            or (b'\\' in data and re.search(rb'\\[ \t\v\f]*\n', data))):
        return Scanner(standard=standard)
    ends = (ct.c_int * (2*len(data)+1))()
    count = scan(len(data), data, ends)
    if count < 0:
        return Scanner(standard=standard)
    return _ScannedLines(data, ends, count, standard)


class _ScannedLines:
    def __init__(self, data, ends, count, standard):
        self.data = data
        self.ends = ends
        self.count = count
        self.index = self.offset = 0
        self.standard = standard

    def parse(self, line):
        start = self.offset
        ascii_line = line.isascii()
        stop = start + (len(line) if ascii_line else len(line.encode()))
        pos = start
        tokens = []
        i = self.index
        while i < self.count and pos < stop:
            end = self.ends[i]
            if ascii_line:
                tokens.append(line[pos-start:end-start])
            else:
                tokens.append(self.data[pos:end].decode())
            pos = end
            i += 1
        if pos != stop:
            raise ValueError(f'Native lexer lost line boundary at byte {stop}')
        self.index, self.offset = i, stop
        if self.standard and ('q' in line or 'Q' in line):
            Scanner.check_standard(tokens)
        return tokens

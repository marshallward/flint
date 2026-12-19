"""Interactive, source-oriented Fortran index. Run from the checkout on Linux."""
from bisect import bisect_right
import ctypes as ct
from dataclasses import dataclass
from difflib import unified_diff
from functools import cache
import io
import mmap
from pathlib import Path
import re
from tempfile import TemporaryDirectory

from bulk import build
from references import Bindings
from flint.declarations import declared_entities
from flint.lexer import Lexer
from flint.locations import statement_locations


@cache
def native():
    with TemporaryDirectory() as tmp:
        lib = build(Path(tmp), False)
    ptr = ct.POINTER(ct.c_int)
    lib.index_files.argtypes = [ct.c_int, ct.POINTER(ct.c_char_p), ptr,
                                *([ct.POINTER(ct.c_void_p)] * 6), ptr]
    lib.index_files.restype = None
    lib.find_names.argtypes = [ct.c_int, ptr, ct.c_int, ptr]
    lib.find_names.restype = ct.c_int
    return lib


def preprocess(source, directories, headers):
    """Mask inactive lines without moving offsets. Reuse Flint's CPP evaluator."""
    data = source.data
    if b'#' not in data:
        return data
    lexer = Lexer(io.StringIO(), directories)
    masked = None
    start = None
    for match in re.finditer(rb'#[^\n]*', data):
        line = data.rfind(b'\n', 0, match.start()) + 1
        if data[line:match.start()].strip():
            continue
        directive = match[0].decode()
        if directive.rstrip().endswith('\\'):
            raise ValueError('Multiline directives are not supported')
        if re.match(r'#\s*include', directive) and not lexer.stop_parsing:
            key = directive, repr(lexer.macros), repr(lexer.fn_macros)
            if key not in headers:
                lexer.preprocess(directive)
                headers[key] = lexer.macros.copy(), lexer.fn_macros.copy()
            else:
                lexer.macros, lexer.fn_macros = (env.copy() for env in headers[key])
        else:
            lexer.preprocess(directive)
        if not lexer.stop_parsing:
            source.environments[match.end()] = lexer.macros.copy(), lexer.fn_macros.copy()
        if lexer.stop_parsing and start is None:
            start = match.start()
        elif not lexer.stop_parsing and start is not None:
            if masked is None:
                masked = bytearray(data)
            masked[start:match.start()] = re.sub(rb'[^\n]', b' ', data[start:match.start()])
            start = None
    if lexer.pp_group_stack:
        raise ValueError('Unclosed CPP conditional')
    return data if masked is None else bytes(masked)


@dataclass(frozen=True)
class Unit:
    source: 'Source'
    kind: str
    name: str
    first: int
    last: int

    def contains(self, match):
        return self.source is match.source and self.first <= match.statement <= self.last


@dataclass(frozen=True)
class Match:
    source: 'Source'
    index: int

    @property
    def statement(self):
        return bisect_right(self.source.statements, self.index) - 1

    @property
    def scope(self):
        return tuple(u.name for u in self.source.units if u.contains(self))

    @property
    def span(self):
        return self.source.lo[self.index], self.source.hi[self.index]

    @property
    def line(self):
        return self.source.data.count(b'\n', 0, self.span[0]) + 1

    @property
    def entity(self):
        """Return Flint's declared entity only at its exact physical name span."""
        if not self.source.candidates[self.statement]:
            return None
        s = self.source
        stmt = s.statement(self.statement)
        start = s.lo[s.statements[self.statement]]
        column = len(s.data[s.data.rfind(b'\n', 0, start)+1:start].decode()) + 1
        locations = {loc.index: loc for loc in statement_locations(stmt, column=column)}
        for entity in declared_entities(stmt, locations=locations) or ():
            loc = entity.location
            if not loc or loc.line != self.line or entity.name.original != self.spelling:
                continue
            a, b = self.span
            prefix = s.data[s.data.rfind(b'\n', 0, a)+1:a].decode()
            if loc.column == len(prefix)+1 and str(entity.name).encode() == s.data[a:b]:
                return entity
        return None

    @property
    def spelling(self):
        a, b = self.span
        return self.source.data[a:b].decode()

    @property
    def role(self):
        """Syntactic role of an explicitly spelled occurrence, not its binding."""
        s = self.source
        start, stop = s.statements[self.statement:self.statement+2]
        i = self.index - start
        words = [s.data[s.lo[k]:s.hi[k]].lower() for k in range(start, stop)]
        if words[0].isdigit():
            words = words[1:]
            i -= 1
        if not words or i < 0:
            return 'name'
        if words[0] == b'use' and i:
            return 'use'
        if words[0] == b'end' and i:
            return 'end'
        if i == 1 and words[0] == b'module' and words[i] != b'procedure':
            return 'module'
        if i and words[i-1] in (b'subroutine', b'function') and b'=' not in words[:i]:
            return words[i-1].decode()
        if i and words[i-1] == b'call' and (i == 1 or words[i-2] == b')'):
            return 'call'
        if i and words[i-1] == b'%':
            return 'component'
        if self.entity is not None:
            return 'declaration'
        return 'name'

    def __repr__(self):
        return f'{self.source.path}:{self.line}: {self.source.text(self.statement)}'


class Source:
    def __init__(self, path):
        self.path = path
        self.environments = {0: ({}, {})}
        self.data = path.read_bytes()
        if b'\r' in self.data or self.data.startswith(b'\xef\xbb\xbf'):
            raise ValueError(f'{path}: expected LF input without BOM')

    def text(self, statement):
        a, b = self.statements[statement:statement+2]
        return self.data[self.lo[a]:self.hi[b-1]].decode()

    def outline(self, events):
        stack = []
        units = []
        for event in events:
            if event > 0:
                kind = self.data[self.lo[event-1]:self.hi[event-1]].decode().lower()
                name = self.data[self.lo[event]:self.hi[event]].decode()
                stack.append((kind, name, bisect_right(self.statements, event)-1))
            elif stack:
                units.append(Unit(self, *stack.pop(), -event-1))
        self.units = sorted(units, key=lambda unit: unit.first)

    def tokens(self, statement):
        a, b = self.statements[statement:statement+2]
        return [self.data[self.lo[i]:self.hi[i]].decode() for i in range(a, b)]

    def statement(self, index):
        """Materialize a Flint Statement, including macro expansion, on demand."""
        offset = self.lo[self.statements[index]]
        env = next(k for k in reversed(self.environments) if k <= offset)
        macros, functions = self.environments[env]
        stream = io.StringIO(self.text(index) + '\n')
        statement = next(Lexer(stream, macros=macros.copy(), fn_macros=functions.copy()))
        statement.source_path = str(self.path)
        statement.line_number = self.data.count(b'\n', 0, offset) + 1
        return statement

    def __repr__(self):
        return f'{self.path} ({len(self.statements)-1} statements)'


class Project:
    def __init__(self, root, includes=()):
        lib = native()
        root = Path(root)
        paths = sorted(root.rglob('*.[fF]90')) if root.is_dir() else [root]
        if not paths:
            raise ValueError('No Fortran files')
        dirs = list(dict.fromkeys(p.parent for p in paths)) + list(includes)
        self.sources = [Source(p) for p in paths]
        n = len(paths)
        headers = {}
        self.directories = dirs
        buffers = (ct.c_char_p * n)(*(preprocess(s, dirs, headers) for s in self.sources))
        sizes = (ct.c_int * n)(*(len(s.data) for s in self.sources))
        counts = (ct.c_int * (3*n))()
        # Reserve worst-case virtual space; pages are committed only on use.
        capacity = sum(sizes) + n
        block = mmap.mmap(-1, 6*capacity*ct.sizeof(ct.c_int), flags=mmap.MAP_PRIVATE)
        view = memoryview(block).cast('i')
        base = ct.addressof(ct.c_int.from_buffer(block))
        offsets = []
        offset = 0
        for size in sizes:
            offsets.append(offset)
            offset += size+1
        arrays = [(ct.c_void_p * n)(*(base + (j*capacity+off)*view.itemsize for off in offsets))
                  for j in range(6)]
        lib.index_files(n, buffers, sizes, *arrays, counts)
        for i, source in enumerate(self.sources):
            nt, ns, ne = counts[3*i:3*i+3]
            if nt < 0:
                raise ValueError(f'{source.path}: scanner error at byte {-nt}')
            for j, (name, length) in enumerate(zip(('lo', 'hi', 'statements', 'hashes'),
                                                   (nt, nt, ns+1, nt))):
                start = j*capacity + offsets[i]
                setattr(source, name, view[start:start+length])
            start = 4*capacity + offsets[i]
            source.outline(view[start:start+ne])
            start = 5*capacity + offsets[i]
            source.candidates = view[start:start+ns]
        self.units = [unit for source in self.sources for unit in source.units]
        self.modules = [unit for unit in self.units if unit.kind == 'module']
        self.bindings = Bindings(self)

    def references(self, declaration):
        """Yield source references excluding the declaration; aliases retain their spelling."""
        yield from self.bindings.references(declaration)

    def rename_diff(self, declaration, name):
        """Preview a binding-based rename, preserving local USE aliases."""
        if not re.fullmatch('[A-Za-z][A-Za-z0-9_]{0,62}', name):
            raise ValueError('Expected a Fortran identifier of at most 63 characters')
        matches = [declaration, *self.bindings.references(declaration, follow_aliases=False)]
        if name.lower() != declaration.spelling.lower():
            affected = {self.bindings.owner(m) for m in matches}
            for hit in self.names(name):
                if self.bindings.owner(hit) in affected and hit.role in ('declaration', 'use'):
                    raise ValueError(f'Possible name conflict: {hit}')
        yield from self.diff(matches, name)

    def names(self, name, *, role=None, within=None):
        """Yield case-insensitive whole name matches, without resolving bindings."""
        if not name.isascii() or not name.isidentifier():
            raise ValueError('Expected an ASCII identifier')
        word = name.lower().encode()
        key = 0
        for ch in word:
            key = (((key << 5) | (key >> 27)) ^ ch) & 0xffffffff
        hits = (ct.c_int * max(len(s.lo) for s in self.sources))()
        find = native().find_names
        for source in self.sources:
            if within is not None and within.source is not source:
                continue
            n = len(source.lo)
            if not n:
                continue
            count = find(n, (ct.c_int*n).from_buffer(source.hashes), key or 1, hits)
            for i in hits[:count]:
                if source.data[source.lo[i]:source.hi[i]].lower() == word:
                    match = Match(source, i)
                    if within is not None and not within.contains(match):
                        continue
                    if role is None or match.role == role:
                        yield match

    def diff(self, matches, replacement):
        """Preview edits to selected occurrences in the indexed snapshot."""
        edits = {}
        for hit in matches:
            edits.setdefault(hit.source, set()).add(hit.span)
        for source, spans in edits.items():
            parts = []
            last = 0
            for a, b in sorted(spans):
                parts.extend((source.data[last:a], replacement.encode()))
                last = b
            parts.append(source.data[last:])
            yield from unified_diff(source.data.decode().splitlines(True),
                                    b''.join(parts).decode().splitlines(True),
                                    str(source.path), str(source.path))

"""Interactive, source-oriented Fortran index. Run from the checkout on Linux."""
from bisect import bisect_left, bisect_right
from collections.abc import Sequence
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
                                *([ct.POINTER(ct.c_void_p)] * 6), ct.POINTER(ct.c_char_p),
                                ct.POINTER(ct.c_void_p), ct.POINTER(ct.c_void_p), ptr]
    lib.index_files.restype = None
    lib.find_names.argtypes = [ct.c_int, ptr, ct.c_int, ptr]
    lib.find_names.restype = ct.c_int
    return lib


def preprocess(source, directories, headers):
    """Mark inactive regions separately; never overwrite original lexemes."""
    data = source.data
    if b'#' not in data:
        return None
    lexer = Lexer(io.StringIO(), directories)
    masked = None
    start = None
    for match in re.finditer(rb'#[^\r\n]*', data):
        line = source.line_start(match.start())
        prefix = data[line:match.start()]
        if (prefix.removeprefix(b'\xef\xbb\xbf') if line == 0 else prefix).strip():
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
        if start is not None and line > start:
            if masked is None:
                masked = bytearray(len(data))
            masked[start:line] = b'\1' * (line-start)
        start = match.end() if lexer.stop_parsing else None
    if lexer.pp_group_stack:
        raise ValueError('Unclosed CPP conditional')
    return bytes(masked) if masked is not None else None


# Mirrors kind_names and inactive_bit in bulk.f90.
KINDS = ('token', 'whitespace', 'comment', 'directive', 'newline',
         'semicolon', 'continuation', 'bom', 'opaque', 'empty')
INACTIVE = 16


@dataclass(frozen=True)
class Lexeme:
    source: 'Source'
    index: int

    @property
    def span(self):
        ends = self.source.ends
        return (ends[self.index-1] if self.index else 0), ends[self.index]

    @property
    def kind(self):
        return KINDS[self.source.kinds[self.index] & (INACTIVE-1)]

    @property
    def inactive(self):
        return bool(self.source.kinds[self.index] & INACTIVE)

    @property
    def liminal(self):
        return self.source.kinds[self.index] != 0

    @property
    def spelling(self):
        a, b = self.span
        return self.source.data[a:b].decode()

    def __str__(self):
        return self.spelling


class Lexemes(Sequence):
    """Lazy views into packed offsets. Slicing materializes only the requested range."""
    def __init__(self, source):
        self.source = source

    def __len__(self):
        return len(self.source.ends)

    def __getitem__(self, index):
        indices = range(len(self))
        if isinstance(index, slice):
            return tuple(Lexeme(self.source, i) for i in indices[index])
        return Lexeme(self.source, indices[index])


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
    def head(self):
        return self.source.gap(self.index)

    @property
    def tail(self):
        return self.source.gap(self.index+1)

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
        return self.source.line_number(self.span[0])

    @property
    def entity(self):
        """Return Flint's declared entity only at its exact physical name span."""
        if not self.source.candidates[self.statement]:
            return None
        s = self.source
        stmt = s.statement(self.statement)
        start = s.lo[s.statements[self.statement]]
        column = len(s.data[s.line_start(start):start].decode()) + 1
        locations = {loc.index: loc for loc in statement_locations(stmt, column=column)}
        for entity in declared_entities(stmt, locations=locations) or ():
            loc = entity.location
            if not loc or loc.line != self.line or entity.name.original != self.spelling:
                continue
            a, b = self.span
            prefix = s.data[s.line_start(a):a].decode()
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
        self.has_cr = b'\r' in self.data

    def line_start(self, offset):
        start = self.data.rfind(b'\n', 0, offset) + 1
        if self.has_cr:
            start = max(start, self.data.rfind(b'\r', start, offset)+1)
        return start

    def line_number(self, offset):
        line = self.data.count(b'\n', 0, offset) + 1
        if self.has_cr:
            line += self.data.count(b'\r', 0, offset) - self.data.count(b'\r\n', 0, offset)
        return line

    @property
    def lexemes(self):
        return Lexemes(self)

    def gap(self, index):
        """Liminals before token index, or after the final token at len(lo)."""
        if not 0 <= index <= len(self.lo):
            raise IndexError(index)
        first = bisect_left(self.ends, self.hi[index-1])+1 if index else 0
        stop = bisect_left(self.ends, self.hi[index]) if index < len(self.lo) else len(self.ends)
        return self.lexemes[first:stop]

    def token(self, index):
        return Match(self, range(len(self.lo))[index])

    def text(self, statement):
        a, b = self.statements[statement:statement+2]
        return self.data[self.lo[a]:self.hi[b-1]].decode()

    def outline(self, events):
        stack = []
        units = []
        for event in events:
            if event > 0:
                kind = self.data[self.lo[event-1]:self.hi[event-1]].decode().lower()
                first = bisect_right(self.statements, event)-1
                name_index = self.statements[first+1]-1 if kind == 'submodule' else event
                name = self.data[self.lo[name_index]:self.hi[name_index]].decode()
                stack.append((kind, name, first))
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
        stream = io.StringIO(self.text(index) + '\n', newline='')
        statement = next(Lexer(stream, macros=macros.copy(), fn_macros=functions.copy()))
        statement[0].head = [str(x) for x in self.gap(self.statements[index])]
        statement[-1].tail = [str(x) for x in self.gap(self.statements[index+1])]
        statement.source_path = str(self.path)
        statement.line_number = self.line_number(offset)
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
        buffers = (ct.c_char_p * n)(*(s.data for s in self.sources))
        masks = (ct.c_char_p * n)(*(preprocess(s, dirs, headers) for s in self.sources))
        sizes = (ct.c_int * n)(*(len(s.data) for s in self.sources))
        counts = (ct.c_int * (4*n))()
        # Reserve worst-case virtual space; pages are committed only on use.
        capacity = sum(sizes) + n
        # Allow for empty continuation fragments: up to two lexemes per byte.
        kinds_start = 8*capacity*ct.sizeof(ct.c_int)
        block = mmap.mmap(-1, kinds_start + 2*capacity, flags=mmap.MAP_PRIVATE)
        view = memoryview(block)[:kinds_start].cast('i')
        kinds = memoryview(block)[kinds_start:]
        base = ct.addressof(ct.c_int.from_buffer(block))
        offsets = []
        offset = 0
        for size in sizes:
            offsets.append(offset)
            offset += size+1
        arrays = [(ct.c_void_p * n)(*(base + (j*capacity+off)*view.itemsize for off in offsets))
                  for j in range(6)]
        boundaries = (ct.c_void_p * n)(*(base + (6*capacity+2*off)*view.itemsize for off in offsets))
        categories = (ct.c_void_p * n)(*(base + kinds_start + 2*off for off in offsets))
        lib.index_files(n, buffers, sizes, *arrays, masks, boundaries, categories, counts)
        for i, source in enumerate(self.sources):
            nt, ns, ne, nr = counts[4*i:4*i+4]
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
            start = 6*capacity + 2*offsets[i]
            source.ends = view[start:start+nr].toreadonly()
            source.kinds = kinds[2*offsets[i]:2*offsets[i]+nr].toreadonly()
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

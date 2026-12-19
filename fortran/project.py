"""Time the source index, optionally comparing each statement with Python."""
import argparse
import json
import os
from statistics import median
import subprocess
from timeit import repeat

from fast import Project, native
from flint.declarations import parse_declaration
from flint.lexer import Lexer
from flint.token import PToken


def verify_cli(project, cli):
    """Compare native branch selection with the Python preprocessor per file."""
    command = [cli, '--cpp']
    for directory in project.directories:
        command.extend(['-I', directory])
    env = dict(os.environ, OMP_NUM_THREADS='1')
    for source in project.sources:
        actual = subprocess.check_output([*command, source.path], env=env, text=True)
        expected = (f'Active source: 1 files, {len(source.lo)} token fragments, '
                    f'{len(source.statements)-1} statements, {len(source.units)} unit headers\n')
        if actual != expected:
            raise AssertionError(f'{source.path}: {actual!r} != {expected!r}')
    print(f'Native --cpp counts matched for {len(project.sources)} files')


def check_expansions(statement, record):
    """Compare both replacement spellings and outer invocation byte ranges."""
    offset = record['span'][0]
    expected = []
    for token in statement:
        display = str(token)
        end = offset + len(display.encode())
        # A list-valued pp is a continued source token, not a macro.
        if isinstance(token, PToken) and isinstance(token.pp, str):
            if display:
                expected.append({'span': [offset, end], 'tokens': []})
            if not token.is_macro_anchor:
                expected[-1]['tokens'].append(token.original)
        offset = end + len(''.join(token.tail).encode())
    actual = record.get('expansions', [])
    if actual != expected:
        raise AssertionError(f'{record["path"]}:{record["line"]}: {actual} != {expected}')
    return len(actual)


def check_declaration(statement, decl, record):
    """Map the Python grammar's token spans back to physical UTF-8 byte ranges."""
    start = offset = record['span'][0]
    spans = []
    for token in statement:
        display = str(token)
        if display:
            start = offset
            offset += len(display.encode())
        # Expansion-only tokens share their invocation's physical spelling.
        spans.append((start, offset))
        offset += len(''.join(token.tail).encode())

    def bounds(pair):
        first, stop = pair
        return [spans[first][0], spans[stop-1][1]]

    expected = (bounds(decl.type_spec), list(map(bounds, decl.attributes)),
                [(statement[i].original, bounds((i, j))) for i, j in decl.entities],
                list(map(bounds, decl.initializations)))
    entities = record['entities']
    actual = (record['type'], record['attributes'], [(e['name'], e['span']) for e in entities],
              [e['initialization'] for e in entities if 'initialization' in e])
    if actual != expected:
        raise AssertionError(f'{record["path"]}:{record["line"]}: {actual} != {expected}')
    return len(entities)


def verify(project, cli=None):
    visible = hidden = declarations = 0
    lexemes = entities = expansions = 0
    for source in project.sources:
        # Rebuild using active token spans interleaved with retained gaps.
        restored = bytearray()
        token = 0
        start = 0
        for end, kind in zip(source.ends, source.kinds, strict=True):
            if kind == 0:
                if (source.lo[token], source.hi[token]) != (start, end):
                    raise AssertionError(f'{source.path}: token {token} disagrees with lexeme stream')
                restored.extend(source.data[source.lo[token]:source.hi[token]])
                token += 1
            else:
                restored.extend(source.data[start:end])
            start = end
        if token != len(source.lo) or restored != source.data:
            raise AssertionError(f'{source.path}: source reconstruction failed')
        lexemes += len(source.ends)
        if cli:
            includes = [f'-I{d}' for d in project.directories]
            lines = subprocess.check_output([cli, 'tag', '--cpp', '--json', *includes, source.path])
            records = list(map(json.loads, lines.splitlines()))
            if len(records) != len(source.statements)-1:
                raise AssertionError(f'{source.path}: native tag count mismatch')
        index = 0
        with source.path.open(encoding='utf8', newline='') as stream:
            for expected in Lexer(stream, project.directories):
                if not expected.source_visible:
                    hidden += 1
                    continue
                parts = [str(t) + ''.join(t.tail) for t in expected]
                text = ''.join(parts).removesuffix(''.join(expected[-1].tail))
                got = source.text(index)
                if text != got:
                    raise AssertionError(f'{source.path}:{expected.line_number}: {text!r} != {got!r}')
                actual = source.statement(index)
                decl = parse_declaration(expected, expected.code_index) if expected.kind == 'declaration' else None
                if cli:
                    record = records[index]
                    if 'expansions' in record or any(isinstance(t, PToken) for t in expected):
                        expansions += check_expansions(expected, record)
                    if (record['line'] != expected.line_number or
                            source.data[slice(*record['span'])] != text.encode() or
                            ('entities' in record) != bool(decl)):
                        raise AssertionError(f'{source.path}:{expected.line_number}: unexpected tag {record}')
                    if decl:
                        entities += check_declaration(expected, decl, record)
                if decl:
                    if not source.candidates[index]:
                        raise AssertionError(f'{source.path}:{expected.line_number}: missed declaration')
                    declarations += 1
                if (actual != expected or actual.kind != expected.kind
                        or actual.line_number != expected.line_number):
                    raise AssertionError(f'{source.path}:{expected.line_number}: {actual!r} != {expected!r}')
                index += 1
        if index != len(source.statements)-1:
            raise AssertionError(f'{source.path}: extra statements')
        visible += index
    print(f'{lexemes:,} retained lexemes reconstructed source byte-for-byte')
    print(f'{visible:,} visible statements matched; {hidden:,} included statements excluded')
    print(f'{declarations:,} recognized declaration statements covered by native filter')
    if cli:
        print(f'{expansions:,} native macro expansions matched Python tokens and source ranges')
        print(f'{entities:,} native entities matched Python declaration spans')


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('root')
    parser.add_argument('-I', dest='includes', action='append', default=[])
    parser.add_argument('--verify', action='store_true')
    parser.add_argument('--verify-cli', metavar='EXECUTABLE', help='check native --cpp counts')
    parser.add_argument('--max-ms', type=float, help='optional local median time budget')
    parser.add_argument('--mom6-baseline', action='store_true',
                        help='check coverage against the recorded MOM6 checkout')
    args = parser.parse_args()
    native()

    def parse():
        return Project(args.root, args.includes)

    project = parse()
    seconds = median(repeat(parse, number=1, repeat=7))
    print(f'{len(project.sources)} files, {sum(len(s.statements)-1 for s in project.sources):,} '
          f'visible statements, median index time {seconds*1000:.2f} ms')
    if args.mom6_baseline:
        counts = (len(project.sources), sum(len(s.data) for s in project.sources),
                  sum(len(s.statements)-1 for s in project.sources),
                  len(project.modules), len(project.units))
        if counts != (245, 12671730, 166828, 245, 2897):
            raise SystemExit(f'MOM6 baseline mismatch (files, bytes, statements, modules, units): {counts}')
    if args.verify or args.mom6_baseline:
        verify(project, args.verify_cli)
    if args.verify_cli:
        verify_cli(project, args.verify_cli)
    if args.max_ms is not None and seconds*1000 > args.max_ms:
        raise SystemExit(f'Index exceeded {args.max_ms:g} ms budget')

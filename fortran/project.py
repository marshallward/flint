"""Time the source index, optionally comparing each statement with Python."""
import argparse
from statistics import median
from timeit import repeat

from fast import Project, native
from flint.declarations import parse_declaration
from flint.lexer import Lexer


def verify(project):
    visible = hidden = declarations = 0
    for source in project.sources:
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
                if expected.kind == 'declaration' and parse_declaration(expected, expected.code_index):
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
    print(f'{visible:,} visible statements matched; {hidden:,} included statements excluded')
    print(f'{declarations:,} recognized declaration statements covered by native filter')


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('root')
    parser.add_argument('-I', dest='includes', action='append', default=[])
    parser.add_argument('--verify', action='store_true')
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
        verify(project)
    if args.max_ms is not None and seconds*1000 > args.max_ms:
        raise SystemExit(f'Index exceeded {args.max_ms:g} ms budget')

import json
import os
import subprocess
import tempfile
from pathlib import Path
import unittest

from bulk import compiler


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
class PreprocessingTests(unittest.TestCase):
    def test_recursive_include_discovery(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src, config = root / 'src', root / 'config'
            framework = src / 'framework'
            first, second = config / 'first', config / 'second'
            for directory in (framework, first, second):
                directory.mkdir(parents=True)
            source = src / 'main.F90'
            source.write_text('#include <memory.h>\nprogram app\nuse PROVIDER\nend\n')
            (src / 'data.f90').write_text('module data\nend module\n')
            (first / 'memory.h').write_text('#include <macros.h>\n')
            (framework / 'macros.h').write_text('#define PROVIDER data\n')
            args = [cli, 'coupling', '--json', src, config]
            rows = json.loads(subprocess.check_output(args))
            self.assertEqual(rows[0]['name'], 'data')
            self.assertEqual(rows[0]['fan_in'], 1)
            strict = subprocess.run([*args, '--strict-includes'], capture_output=True)
            self.assertEqual(strict.returncode, 2)
            self.assertIn(b'cannot process include <memory.h>', strict.stderr)
            (second / 'memory.h').write_text('#error wrong config\n')
            ambiguous = subprocess.run(args, capture_output=True, text=True)
            self.assertEqual((ambiguous.returncode, ambiguous.stdout), (2, ''))
            for detail in ('ambiguous include memory.h', str(first / 'memory.h'), str(second / 'memory.h'), '-I'):
                self.assertIn(detail, ambiguous.stderr)
            for options in (['-I', first], ['-I', first, '-I', second], ['--exclude', second],
                            ['--strict-includes', '-I', first, '-I', framework]):
                self.assertEqual(rows, json.loads(subprocess.check_output([*args, *options])))
            deps = json.loads(subprocess.check_output([cli, 'dependencies', '--json', '-I', first, src, config]))
            self.assertEqual(deps[1]['includes'], sorted(map(str, [first / 'memory.h', framework / 'macros.h'])))

    def test_header_paths_and_local_precedence(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src, inc = root / 'src', root / 'inc'
            src.mkdir()
            (inc / 'nested' / 'group').mkdir(parents=True)
            (inc / '.hidden').mkdir()
            (src / 'app.F90').write_text('#include "local.h"\n#include <group/flags>\ninteger :: FIELD\n')
            (src / 'local.h').write_text('#define FIELD selected\n')
            (inc / 'local.h').write_text('#error not local\n')
            (inc / 'nested/group/flags').write_text('#define ENABLE 1\n')
            (inc / 'flags').write_text('#error different suffix\n')
            (inc / '.hidden/group').mkdir()
            (inc / '.hidden/group/flags').write_text('#error hidden\n')
            args = [cli, 'tag', '--cpp', '--json', src, inc, '-I', inc]
            row = json.loads(subprocess.check_output(args))
            self.assertEqual(row['entities'][0]['name'], 'selected')
            self.assertEqual(row, json.loads(subprocess.check_output([*args, str(inc) + '/./nested'])))

    def test_fortran_include_fallback(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / 'a').mkdir()
            (root / 'b').mkdir()
            (root / 'lib.f90').write_text("module lib\ninclude 'body.inc'\nend module\n")
            (root / 'a/body.inc').write_text('integer :: n\n')
            args = [cli, 'dependencies', '--json', root]
            row, = json.loads(subprocess.check_output(args))
            self.assertEqual(row['includes'], [str(root / 'a/body.inc')])
            (root / 'b/body.inc').touch()
            error = subprocess.run(args, capture_output=True)
            self.assertEqual(error.returncode, 2)
            self.assertIn(b'ambiguous include body.inc', error.stderr)
            self.assertEqual([row], json.loads(subprocess.check_output([*args, '-I', root / 'a'])))

    def test_cpp_block_comments(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'comments.F90')
            for eol in (b'\n', b'\r\n', b'\r'):
                data = eol.join([b'#define N 4', b'x = N /* quote " and !', b'#error hidden',
                                 b'*/ + /* **/ 2', b's = "/*" // \'*/\' ! /*', b'#if 0',
                                 b'ignored=1/*disabled*/', b'#endif', b'y = 3/**/+4'])
                path.write_bytes(data)
                cmd = [cli, 'tag', '--tree', '--json', '--cpp', path]
                rows = list(map(json.loads, subprocess.check_output(cmd).splitlines()))
                self.assertEqual([r['line'] for r in rows], [2, 5, 9])
                self.assertEqual([r['expressions'][0]['tokens'] for r in rows],
                                 [['4', '+', '2'], ['"/*"', '//', "'*/'"], ['3', '+', '4']])
                self.assertEqual(data[slice(*rows[-1]['span'])], b'y = 3/**/+4')
                fragments = {}
                cursor = 0
                for line in subprocess.check_output([cli, 'lexemes', '--cpp', path], text=True).splitlines():
                    _, start, end, kind = line.rsplit(':', 3)
                    self.assertEqual(int(start), cursor)
                    fragments[data[cursor:int(end)]] = kind.strip()
                    cursor = int(end)
                self.assertEqual(cursor, len(data))
                self.assertEqual(fragments[b'#error hidden'], 'comment')
                self.assertEqual(fragments[b'/*disabled*/'], 'comment inactive')
                self.assertEqual(fragments[eol], 'newline')
                self.assertEqual(path.read_bytes(), data)
                for invalid in (b'#if 1/0', b'z=1.0Q2'):
                    path.write_bytes(data + eol + invalid)
                    result = subprocess.run(cmd, capture_output=True)
                    self.assertEqual(result.returncode, 2)
                    self.assertIn(b':10:', result.stderr)
            path.write_text('x=1 /* missing end\n')
            self.assertEqual(subprocess.run([cli, 'index', path], capture_output=True).returncode, 0)
            result = subprocess.run(cmd, capture_output=True)
            self.assertEqual(result.returncode, 2)
            self.assertIn(b':1: unterminated CPP block comment', result.stderr)

    def test_openmp_conditional_source(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'conditional.F90')
            path.write_text('!$omp parallel\n  !$ x = 1 + &\n  !$ 2\n!$omp end parallel\n')
            cmd = [cli, 'tag', '--tree', '--compact', path]
            self.assertEqual(subprocess.check_output(cmd), b'')
            self.assertIn(b'add(1, 2)', subprocess.check_output([*cmd, '--openmp']))
            path.write_text("x=1+&\n!$ 2\ns='ab&\n!$&cd'\n!$ t='ef&\n&gh'\n!$omp barrier\n")
            result = subprocess.check_output([*cmd, '--openmp'], text=True)
            self.assertEqual([s.split('rhs: ')[1] for s in result.splitlines()],
                             ['add(1, 2)', "'abcd'", "'efgh'"])
            path.write_text('c$    integer n\n!$    n=1\n*$   &+2\nc$omp parallel\n')
            self.assertIn(b'add(1, 2)', subprocess.check_output([*cmd, '--openmp', '--fixed-form']))
            path.write_text('#define N 3\n#include "body.inc"\n#if 0\n!$ x=0\n#endif\n')
            (path.parent / 'body.inc').write_text('!$ x = N /* hidden */ + 1\n')
            out = subprocess.check_output([cli, 'tag', '--expanded', '--json', '--cpp', '--openmp', path])
            row, = map(json.loads, out.splitlines())
            self.assertEqual(row['tokens'], ['x', '=', '3', '+', '1'])
            path.write_bytes(b'!$ x=1 /* keep\r\n    */ + 2\r\n#if 0\r\n!$ x=skip\r\n#endif\r\n')
            result = subprocess.run([cli, 'format', '--openmp', '--cpp', '--write', path], capture_output=True)
            self.assertIn(result.returncode, (0, 1))
            self.assertEqual(path.read_bytes(), b'!$ x = 1 /* keep\r\n    */ + 2\r\n#if 0\r\n!$ x=skip\r\n#endif\r\n')

    def test_macro_inventory(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / 'a.F90').write_bytes(
                b'! #ifdef not_a_macro\r\n#undef Local\r\n#ifndef Local\r\n'
                b'#define Maybe(x) x\r\n#endif\r\n#if defined(Maybe) && \\\r\n'
                b'    local > 0x10UL /* ignore */\r\n#endif\r\n#include "unavailable.h"\r\n')
            (root / 'b.F90').write_text('#ifdef Local\n#endif\n')
            result = subprocess.check_output([cli, 'macros', '--json', root])
            counts = {r['name']: r for r in map(json.loads, result.splitlines())}
            self.assertEqual(set(counts), {'Local', 'Maybe', 'local'})
            self.assertEqual(counts['Local'], dict(name='Local', tests=2, before_set=1, defines=0, undefs=1))
            self.assertEqual(counts['Maybe']['before_set'], 1)
            result = subprocess.check_output([cli, 'macros', 'Maybe', '--json', root])
            self.assertEqual([(r['line'], r['directive']) for r in map(json.loads, result.splitlines())],
                             [(4, 'define'), (6, 'if')])

    def test_semantic_macro_tokens(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            path = root / 'macros.F90'
            (root / 'inner.h').write_text('#define SZI_(G) G%isd:G%ied\n')
            (root / 'outer.h').write_text('#include "inner.h"\n#define ALLOC_(x) allocate(x)\n')
            data = b'''#include "outer.h"
#define DECL(n) real :: n(SZI_(G))
#define PAIR(a,b) a+b
#define ALIAS PAIR
#define TARGET() ALIAS
#define ERASE(x)
#define N 3
#define SIZE N
#define DOUBLE(x) (x+x)
#define SELF(x) SELF(x)
#define A B
#define B A
DECL(h)
ALLOC_(h(SZI_(G)))
x = TARGET()(f(1, 2), & ! comment
             & g("a,b"))
y = DOUBLE(DOUBLE(SIZE))
z = SELF(A)
ERASE(call_me())
print *, "N", n, N
#undef N
#define N 5
y = SIZE
'''.replace(b'\n', b'\r\n')
            path.write_bytes(data)
            out = subprocess.check_output([cli, 'tag', '--cpp', '--json', path])
            rows = list(map(json.loads, out.splitlines()))
            self.assertEqual(rows[0]['entities'], [{'name': 'h', 'span': rows[0]['span']}])
            self.assertEqual(data[slice(*rows[0]['type'])], b'DECL(h)')
            replacements = [r['expansions'][0]['tokens'] for r in rows]
            self.assertEqual([''.join(tokens) for tokens in replacements], [
                'real::h(G%isd:G%ied)', 'allocate(h(G%isd:G%ied))',
                'f(1,2)+g("a,b")', '((3+3)+(3+3))', 'SELF(A)', '', '3', '5'])
            self.assertEqual(replacements[2][-2], '"a,b"')
            self.assertEqual(rows[5]['kind'], 'empty')
            self.assertEqual(len(rows[6]['expansions']), 1)
            self.assertEqual(data[slice(*rows[2]['expansions'][0]['span'])],
                             b'TARGET()(f(1, 2), & ! comment\r\n             & g("a,b"))')
            raw = subprocess.check_output([cli, 'tag', '--json', path])
            self.assertNotIn(b'"expansions"', raw)
            self.assertEqual(subprocess.run([cli, 'find', 'isd', '--cpp', path],
                                            capture_output=True).returncode, 1)
            self.assertEqual(path.read_bytes(), data)

    def test_cpp_source_modes(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            driver = Path(tmp, 'driver.F90')
            header = Path(tmp, 'template.inc')
            driver.write_text('#define T Int\n#include "template.inc"\n')
            header.write_text('''#ifdef TRAD
#define ID(a) a
#define CAT(a,b) ID(a)b
#define CAT3(a,b,c) CAT(a,b)c
#else
#define RAW(a,b) a ## b
#define CAT(a,b) RAW(a,b)
#define CAT3(a,b,c) CAT(CAT(a,b),c)
#endif
module CAT3(Vector,T,Module)
integer :: CAT(field,T)
end module
''')
            def run(*args):
                return list(map(json.loads, subprocess.check_output(
                    [cli, 'tag', '--expanded', '--json', *args, driver]).splitlines()))
            trad = run('--cpp-mode=traditional', '-DTRAD')
            self.assertEqual(trad, run('--cpp-mode', 'paste'))
            self.assertEqual(trad[0], dict(driver=str(driver), path=str(header), line=10,
                                           statement=1, kind='module', tokens=['module','VectorIntModule']))
            self.assertEqual(trad[1]['tokens'], ['integer','::','fieldInt'])
            self.assertEqual(run('-DTRAD')[0]['tokens'], ['module','Vector','Int','Module'])
            driver.write_text('''#define T Int
#define RAW(a,b) a##b
#define WRAP(a,b) RAW(a,b)
#define THREE(a,b,c) a##b##c
#define fieldInt resolved
#define OBJ foo ## 2
print *, RAW(field,T), WRAP(field,T), THREE(x,,z), RAW(,y), RAW(z,), OBJ
print *, "a" // "b"
''')
            rows = run('--cpp-mode=paste')
            self.assertEqual(rows[0]['tokens'][3::2], ['fieldT','resolved','xz','y','z','foo2'])
            self.assertEqual(rows[1]['tokens'][-3:], ['"a"','//','"b"'])
            for body in ['a ##', '## a', 'a ## ## b', 'a ## +', 'a ## "s"']:
                driver.write_text(f'#define BAD(a,b) {body}\ninteger :: BAD(x,y)\n')
                with self.assertRaises(subprocess.CalledProcessError, msg=body):
                    run('--cpp-mode=paste')

    def test_macro_generated_documentation(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            source = root / 'demo.F90'
            header = root / 'decls.h'
            header.write_text('#define NAME from_header\nDECLARE(NAME)\n#undef NAME\n')
            source.write_text('''#define MODULE_NAME Demo
#define DECLARE(x) integer :: x
#define ROUTINE(x) subroutine x(i)
#define DO_WORK(x) call work(x)
module MODULE_NAME
#include "decls.h"
contains
ROUTINE(run)
DECLARE(i) !< Number of steps.
DO_WORK(i)
end subroutine
ROUTINE(work)
DECLARE(i)
end subroutine
end module
''')
            result = subprocess.run([cli, 'check-docs', '--arguments', source], capture_output=True, text=True)
            self.assertEqual(result.returncode, 1)
            self.assertEqual(result.stdout.splitlines(), [
                f'{header}:2: missing-documentation: variable Demo::from_header',
                f'{source}:13: missing-documentation: argument Demo::work::i'])
            subprocess.run([cli, 'gendoc', source, '-o', root / 'docs'], check=True)
            page = (root / 'docs/demo.rst').read_text()
            self.assertIn('subroutine run(i)', page)
            self.assertIn('**i** :: Number of steps.', page)
            self.assertIn('Calls into\n     `work <flint-demo-1work_>`__', page)
            self.assertIn('Called by', page)
            source.write_text('''#define DECL(x) integer :: x
module m
DECL( & ! ordinary
  & a &
  & ) !< Documented.
DECL( & !< Internal only
  b)
end module
''')
            result = subprocess.run([cli, 'check-docs', source], capture_output=True, text=True)
            self.assertEqual(result.stdout.splitlines(), [f'{source}:6: missing-documentation: variable m::b'])

    def test_invalid_source_macros(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'bad.F90')
            for definition, use in [('PAIR(a,b) a+b', 'PAIR(1)'), ('PAIR(a,b) a+b', 'PAIR(1,2'),
                                    ('NAME(x) prefix ## x', 'NAME(a)')]:
                path.write_text(f'#define {definition}\nx = {use}\n')
                result = subprocess.run([os.environ['FLINT_NATIVE'], 'tag', '--cpp', path],
                                        capture_output=True, text=True)
                self.assertEqual(result.returncode, 2, result)
                self.assertIn(definition.split('(')[0], result.stderr)

    def test_preprocess_before_joining_names(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp, 'split.F90')
            src.write_text('#define VAL 8\n#define PRE longer\ninteger :: VA&\n&L,PRE&\n&fix\nend\n')
            rows = subprocess.check_output([os.environ['FLINT_NATIVE'], 'tag', '--cpp', '--json', src])
            decl = json.loads(rows.splitlines()[0])
            self.assertEqual([e['name'] for e in decl['entities']], ['VAL', 'longerfix'])
            self.assertEqual(src.read_bytes()[slice(*decl['expansions'][0]['span'])], b'PRE&\n&fix')

    def test_expansion_order_does_not_choose_a_binding(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'order.F90')
            for body in ('box%X + X', 'X + box%X'):
                text = f'''#define BOTH(X) {body}
#define DUP(X) X+X
#define IGNORE(X) 0
module api
type t
real :: f(2,2), g(2,2)
end type
real :: f(2,2)
contains
real function g(i,j)
integer :: i,j
g=i+j
end
end module
subroutine run(box)
use api
type(t) :: box
print *, BOTH(f(1,2)), BOTH(g(1,2)), DUP(f(1,2)), DUP(g(1,2))
print *, IGNORE(g(1,2)), DUP(missing(3,4)), g(5,6)
end
'''
                path.write_text(text)
                subprocess.run([os.environ['FLINT_NATIVE'], 'format', '--cpp', '--only',
                                'callable-comma-spacing', '--write', path], check=True, capture_output=True)
                self.assertEqual(path.read_text(), text.replace('DUP(g(1,2))', 'DUP(g(1, 2))')
                                 .replace('g(5,6)', 'g(5, 6)'))

    def test_macro_history_in_block_headers(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            path = root / 'history.F90'
            (root / 'outer.h').write_text('DECL(FIELD)\n#include "nested.h"\nDECL(FIELD)\n')
            (root / 'nested.h').write_text('#undef FIELD\n#define FIELD b\n')
            definitions = ''.join(f'#define VALUE{i} {i}\n' for i in range(160))
            changes = ''.join(f'#undef VALUE{i}\n' for i in range(0, 160, 3))
            text = definitions + changes + '''#define FIELD a
#define DECL(n) real :: n(2,2)
#define SHOW FIELD
subroutine run
real, external :: a,b
block
#include "outer.h"
#if VALUE1 == 1 && VALUE158 == 158 && !defined(VALUE3)
print *, a(1,2), b(1,2), SHOW(1,2)
#endif
end block
print *, a(3,4), b(3,4)
end
'''
            path.write_text(text)
            cli = os.environ['FLINT_NATIVE']
            rows = list(map(json.loads, subprocess.check_output([cli, 'tag', '--cpp', '--json', path]).splitlines()))
            self.assertEqual(rows[3]['expansions'][0]['tokens'], ['b'])
            subprocess.run([cli, 'format', '--cpp', '--only', 'callable-comma-spacing', '--write', path],
                           check=True, capture_output=True)
            self.assertEqual(path.read_text(), text.replace('(3,4)', '(3, 4)'))

    def test_reincluded_header_versions(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            path = root / 'many.F90'
            # The child is indexed before the parent. The parent's first
            # declaration must still see the pre-include definition.
            (root / 'outer.h').write_text('DECL(ALIAS)\n#include "child.h"\nDECL(ALIAS)\n')
            (root / 'child.h').write_text('DECL(field)\n#undef FIELD\n#define FIELD AFTER\n')
            text = '#define ALIAS FIELD\n#define DECL(n) real :: n(2,2)\nsubroutine run\n'
            for i in range(80):
                text += (f'#define FIELD a{i}\n#define field b{i}\n#define AFTER c{i}\n'
                         '#include "outer.h"\n#undef FIELD\n#undef field\n#undef AFTER\n')
            text += 'real, external :: FIELD\n'
            for i in range(80):
                text += f'print *, a{i}(1,2), b{i}(1,2), c{i}(1,2)\n'
            text += 'print *, FIELD(3,4)\nend\n'
            path.write_text(text)
            subprocess.run([os.environ['FLINT_NATIVE'], 'format', '--cpp', '--only',
                            'callable-comma-spacing', '--write', path], check=True, capture_output=True)
            self.assertEqual(path.read_text(), text.replace('(3,4)', '(3, 4)'))

    def test_quoted_macro_arguments(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp, 'quoted.F90')
            original = ('#define STR(x) "x"\n#define F(x) STR(x)\nprogram demo\n'
                        'print *, F(max(1,2)), STR(1==2), STR(key = val), max(3,4)\nend\n')
            src.write_text(original)
            def run():
                subprocess.run([*compiler(), src, '-o', 'demo'], cwd=tmp, check=True)
                return subprocess.check_output(['./demo'], cwd=tmp)
            before = run()
            rows = subprocess.check_output([os.environ['FLINT_NATIVE'], 'tag', '--cpp', '--json', src])
            sites = json.loads(rows.splitlines()[1])['expansions']
            self.assertEqual([s.get('opaque') for s in sites], [True, True, True])
            for flags in ([], ['--cpp']):
                for rule in ('callable-comma-spacing', 'operator-spacing', 'assignment-spacing'):
                    src.write_text(original)
                    subprocess.run([os.environ['FLINT_NATIVE'], 'format', *flags, '--only', rule,
                                    '--write', '--diff', src], check=True, capture_output=True)
                    expected = original.replace('max(3,4)', 'max(3, 4)') if rule == 'callable-comma-spacing' else original
                    self.assertEqual(src.read_text(), expected)
                    if rule == 'callable-comma-spacing':
                        self.assertEqual(run(), before)

    def test_split_tokens_with_expansion(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'split.F90')
            data = (b'#define DECL(x) real :: x\n#define VALUE 2\n#define ID(x) x\n'
                    b'DECL(va&\n&lue1)\nreal :: va&\n&lue2\n'
                    b'val&\n&ue2=VALUE\nprint *, ID(1.0&\n&e-3), ID("ab&\n& cd")\nend\n')
            path.write_bytes(data)
            cmd = [cli, 'tag', '--json', '--cpp', path]
            rows = list(map(json.loads, subprocess.check_output(cmd).splitlines()))
            self.assertEqual(rows[0]['entities'][0]['name'], 'value1')
            self.assertEqual(data[slice(*rows[0]['entities'][0]['span'])], b'DECL(va&\n&lue1)')
            self.assertEqual(data[slice(*rows[1]['entities'][0]['span'])], b'va&\n&lue2')
            self.assertEqual(data[slice(*rows[2]['expansions'][0]['span'])], b'VALUE')
            self.assertEqual(rows[2]['kind'], 'assignment')
            self.assertEqual([e['tokens'] for e in rows[3]['expansions']], [['1.0e-3'], ['"ab cd"']])
            self.assertEqual(path.read_bytes(), data)

    def test_native_conditionals(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / 'settings.h').write_text('#include "defaults.h"\n#undef OFF\n')
            (root / 'defaults.h').write_text('#define LIMIT 4\n')
            source = root / 'demo.F90'
            source.write_text("""#include <settings.h>
#if defined(OFF) || !defined(ON)
integer :: item
#elif LIMIT * 2 + 1 == VALUE && defined/**/(ON)
  #if 0
  #include "missing.h"
  #define BAD
  #endif
  #ifndef BAD
  real :: item
  #endif
#else
logical :: item
#endif
""")
            def find(*options):
                return subprocess.check_output([os.environ['FLINT_NATIVE'], '--find', 'item',
                                                *options, source], text=True, stderr=subprocess.PIPE)
            self.assertIn('3 matches', find())
            self.assertIn(':3:12: item', find('-I', root, '-DON', '-UON'))
            selected = find('-I'+tmp, '-DOFF', '-DON', '-DVALUE=9')
            self.assertIn('1 matches', selected)
            self.assertIn(':10:11: item', selected)
            self.assertIn(':13:12: item', find('-I', root, '-DON'))
            source.write_text('#if 1\ninteger :: item\n')
            with self.assertRaises(subprocess.CalledProcessError) as error:
                find('--cpp')
            self.assertIn('missing #endif', error.exception.stderr)

    def test_conditional_macro_expansion(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / 'flags.h').write_text(
                '#define MASK (1U << BIT)\n#define TEST(x, y) (((x) & (y)) != 0)\n'
                '#define CHECK TEST\n#define ENABLED CHECK\n#define VALUE() 0x10UL\n'
                '#define APPLY(f) f()\n'
                '#define SUM(a,b) ((a)+(b))\n#define RAW 1+2\n')
            source = root / 'conditions.F90'
            source.write_text('''#include "flags.h"
#define BIT 4
#if !defined(TEST) || TEST || defined(test)
integer :: wrong1
#elif ENABLED(SUM(APPLY(VALUE), SUM(2, 3)), MASK) && RAW*3 == 7
integer :: first
#endif
#undef BIT
#define BIT 5
#if TEST(VALUE(), MASK)
integer :: wrong2
#elif (BIT > 4 ? 010 : 1/0) == 8 && (-4 >> 1) == -2 && 0b11 == 3
integer :: second
#endif
#define A B
#define B A
#if A || (0 && 1/0)
integer :: wrong3
#elifndef ABSENT
integer :: third
#elif 1/0
integer :: wrong4
#endif
#undef TEST
#ifdef TEST
integer :: wrong5
#elifdef FLAG
integer :: fourth
#endif
''')
            result = subprocess.check_output([os.environ['FLINT_NATIVE'], 'tag', '--json', '-DFLAG', source])
            self.assertEqual([json.loads(row)['entities'][0]['name'] for row in result.splitlines()],
                             ['first', 'second', 'third', 'fourth'])

    def test_spliced_directive_ranges(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'splice.F90')
            for eol in (b'\n', b'\r\n', b'\r'):
                data = eol.join([b'#define MATCH(x) \\', b'  ((x) == 12)', b'#if MAT\\',
                                 b'CH(1\\', b'2) && defined/**/(MATCH)', b'integer :: selected',
                                 b'#else', b'integer :: inactive', b'#endif'])
                path.write_bytes(data)
                rows = subprocess.check_output([cli, 'tag', '--json', '--cpp', path]).splitlines()
                row, = map(json.loads, rows)
                self.assertEqual(row['line'], 6)
                self.assertEqual(data[slice(*row['span'])], b'integer :: selected')
                for options in ([], ['--cpp']):
                    lines = subprocess.check_output([cli, 'lexemes', *options, path], text=True)
                    cursor = 0
                    for line in lines.splitlines():
                        _, start, end, kind = line.rsplit(':', 3)
                        self.assertEqual(int(start), cursor)
                        cursor = int(end)
                        if cursor <= data.index(b'integer'):
                            self.assertIn(kind.strip(), ('directive', 'newline'))
                    self.assertEqual(cursor, len(data))

    def test_invalid_conditions_fail_at_directive(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'invalid.F90')
            for expr in ('PAIR(1)', 'PAIR(1,2', '0xg', '1/0', '1 ? 2', 'defined()', '2 + \\\n  )'):
                path.write_text(f'#define PAIR(a,b) a+b\n#if {expr}\nx=1\n#endif\n')
                result = subprocess.run([os.environ['FLINT_NATIVE'], 'index', '--cpp', path],
                                        text=True, capture_output=True)
                self.assertEqual(result.returncode, 2, expr)
                self.assertIn(f'{path}:2:', result.stderr)

    def test_per_file_definitions(self):
        with tempfile.TemporaryDirectory() as tmp:
            first = Path(tmp, 'first.F90')
            second = Path(tmp, 'second.F90')
            first.write_text('#undef FEATURE\n#ifdef FEATURE\ninteger :: x\n#endif\n')
            second.write_text('#if defined FEATURE && (FEATURE == 2 || 1/0)\nreal :: x\n#endif\n')
            for threads in ('1', '2'):
                result = subprocess.check_output(
                    [os.environ['FLINT_NATIVE'], '-DFEATURE=2', first, second], text=True,
                    env=dict(os.environ, OMP_NUM_THREADS=threads))
                self.assertIn('Active source: 2 files, 3 token fragments, 1 statements', result)

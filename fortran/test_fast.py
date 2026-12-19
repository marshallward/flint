import os
import subprocess
import tempfile
from pathlib import Path
import unittest

from fast import Project
from generate_states import HERE, write_states
from flint.tools.gendoc import generate_docs


class SourceIndexTests(unittest.TestCase):
    def test_lossless_liminals(self):
        data = (b'\xef\xbb\xbf! caf\xc3\xa9\r\n#if 0\r\ninteger :: hidden ! disabled\r\n'
                b'#endif\r  real :: x; x = & ! continue\n  & 2  ! tail')
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'demo.F90')
            path.write_bytes(data)
            p = Project(path)
            s, = p.sources
            self.assertEqual(''.join(map(str, s.lexemes)).encode(), data)
            self.assertEqual(s.lexemes[0].kind, 'bom')
            self.assertEqual([str(x) for x in s.lexemes if x.kind == 'newline'],
                             ['\r\n', '\r\n', '\r\n', '\r', '\n'])
            hidden, = [x for x in s.lexemes if str(x) == 'hidden']
            self.assertTrue(hidden.inactive and hidden.liminal)
            self.assertEqual(list(p.names('hidden')), [])
            x, use = p.names('x')
            self.assertEqual(x.line, 5)
            self.assertEqual(x.tail, use.head)
            self.assertEqual([x.kind for x in x.tail], ['semicolon', 'whitespace'])
            self.assertEqual(s.statement(0)[-1].tail, [';', ' '])
            self.assertEqual(s.statement(1)[0].head, [';', ' '])
            self.assertEqual([str(x) for x in s.token(-1).head],
                             [' ', '&', ' ', '! continue', '\n', '  ', '&', ' '])
            self.assertEqual([str(x) for x in s.token(-1).tail], ['  ', '! tail'])
            parts = [str(x) for x in s.gap(0)]
            for i in range(len(s.lo)):
                token = s.token(i)
                parts.append(token.spelling)
                parts.extend(map(str, token.tail))
            self.assertEqual(''.join(parts).encode(), data)
            if os.getenv('FLINT_NATIVE'):
                output = subprocess.check_output(
                    [os.environ['FLINT_NATIVE'], '--cpp', '--lexemes', path], text=True)
                self.assertEqual(output.splitlines()[:-1], [
                    f'{path}:{x.span[0]}:{x.span[1]}: {x.kind}' + (' inactive' if x.inactive else '')
                    for x in s.lexemes])

    def test_no_active_tokens(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'demo.F90')
            for data in (b'', b'! lone comment', b'#if 0\n\xce\xb1\n#endif\n', b' \t\r\n'):
                with self.subTest(data=data):
                    path.write_bytes(data)
                    s, = Project(path).sources
                    self.assertEqual(len(s.lo), 0)
                    self.assertEqual(''.join(map(str, s.gap(0))).encode(), data)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the library')
    def test_parallel_native_documentation(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / 'math.F90').write_text("""!> A naïve example.
module math
#define FACTOR 2
contains
!> Double the input.
subroutine twice(x)
real, intent(inout) :: x !< Value
x = FACTOR*x
end subroutine twice
end module math
""", encoding='utf8')
            (root / 'user.F90').write_text("""module user
use math
contains
subroutine run()
real :: x
call twice(x)
end subroutine run
end module user
""")
            options = dict(link_format='html', index_file='index.rst', call_graphs='dot')
            expected = generate_docs([root], root/'python', **options)
            actual = generate_docs([root], root/'native', native=True, jobs=2, **options)
            self.assertEqual(expected, actual)

            def generated(folder):
                return {p.relative_to(folder): p.read_bytes() for p in folder.rglob('*') if p.is_file()}

            self.assertEqual(generated(root/'python'), generated(root/'native'))

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_native_cli(self):
        files = sorted((HERE / 'fixtures').glob('*.[fF]90'))

        def run(*args, threads='2'):
            return subprocess.check_output(
                [os.environ['FLINT_NATIVE'], *args, *files], text=True,
                env=dict(os.environ, OMP_NUM_THREADS=threads))

        summary = run()
        self.assertEqual(summary, run(threads='1'))
        self.assertIn('3 unit headers', summary)
        self.assertIn('module geometry', run('--outline'))
        found = run('--find', 'area')
        self.assertIn('demo.f90:4:24: AREA', found)
        self.assertIn('5 matches', found)

    def test_native_scanner_table(self):
        with tempfile.TemporaryDirectory() as tmp:
            write_states(Path(tmp))
            self.assertEqual((HERE / 'states.inc').read_text(),
                             (Path(tmp) / 'states.inc').read_text())

    def test_host_and_import_bindings(self):
        with tempfile.TemporaryDirectory() as tmp:
            Path(tmp, 'host.F90').write_text("""module host
integer :: x
integer :: taken
type :: record
integer :: x
end type
contains
subroutine outer()
call f(x=X, other=obj%x)
contains
subroutine nested(x)
integer :: x
x = x+1
end subroutine
end subroutine
end module
""")
            Path(tmp, 'client.F90').write_text("""module client
use host, only: local => x
contains
subroutine run()
local = local+1
end subroutine
end module
""")
            p = Project(tmp)
            host = next(m for m in p.modules if m.name == 'host')
            x, component, dummy = p.names('x', within=host, role='declaration')
            self.assertEqual([(r.line, r.spelling) for r in p.references(x)],
                             [(9, 'X'), (2, 'x'), (5, 'local'), (5, 'local')])
            self.assertEqual([r.line for r in p.references(dummy)], [11, 13, 13])
            diff = ''.join(p.rename_diff(x, 'total'))
            self.assertIn('+use host, only: local => total', diff)
            self.assertIn('+call f(x=total, other=obj%x)', diff)
            self.assertNotIn('-local =', diff)
            with self.assertRaises(ValueError):
                list(p.rename_diff(x, 'taken'))
            with self.assertRaises(ValueError):
                list(p.references(component))

    def test_exact_occurrences(self):
        text = """module example
integer :: x
contains
subroutine run(n)
integer :: n; real, dimension(n) :: x, &
    y(n)
#if 0
call change(x)
#endif
print *, 'change &
 &x'
if (n>0) call change(X) ! change(x)
end subroutine run
end module example
"""
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / 'demo.F90'
            path.write_text(text)
            p = Project(path)
            module, run = p.units
            self.assertEqual([module.name, run.name], ['example', 'run'])
            self.assertEqual([h.line for h in p.names('x', within=run)], [5, 12])
            self.assertEqual([h.line for h in p.names('n', role='declaration')], [5])
            y, = p.names('Y', role='declaration')
            self.assertEqual(y.entity.location.line, 6)
            self.assertEqual(y.scope, ('example', 'run'))
            call, = p.names('change')
            self.assertEqual(call.role, 'call')
            self.assertIn('+if (n>0) call renamed(X) ! change(x)', ''.join(p.diff([call], 'renamed')))
            self.assertEqual(path.read_text(), text)


if __name__ == '__main__':
    unittest.main()

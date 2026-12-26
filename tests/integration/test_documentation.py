import os
import subprocess
import sys
import tempfile
from pathlib import Path
import unittest

from generate_states import HERE
from flint.tools.gendoc import generate_docs


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
class DocumentationTests(unittest.TestCase):
    def test_docs_commands(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            source = root / 'demo.f90'
            source.write_text('module demo\nreal :: missing\nend module\n')
            for cli in ([os.environ['FLINT_NATIVE']], [sys.executable, '-m', 'flint']):
                def run(*args):
                    return subprocess.run([*cli, *args], capture_output=True, cwd=HERE.parent)

                self.assertEqual(run('docs', 'unknown').returncode, 2)
                self.assertEqual(run('docs', '--help').stdout, run('docs').stdout)
                check = run('docs', 'check', source)
                self.assertEqual(check.returncode, 1)
                self.assertIn(b'missing-documentation', check.stdout)
                self.assertEqual(check.stdout, run('check-docs', source).stdout)
                for name, args in [('new', ['docs', 'generate']), ('old', ['gendoc'])]:
                    result = run(*args, source, '-o', root / name, '--index', 'index.rst')
                    self.assertEqual(result.returncode, 0, result.stderr)
                for page in ('demo.rst', 'index.rst'):
                    self.assertEqual((root / 'new' / page).read_bytes(), (root / 'old' / page).read_bytes())
                    for name in ('new', 'old'):
                        (root / name / page).unlink()

    def test_native_documentation(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            path = root / 'api.F90'
            path.write_text('''!> The API: use `advance` to update a field.
module API
  private
  public :: advance
  !> State vector.
  type :: field
    real :: val !< Value [m].
  end type field
  !> Generic entry.
  interface advance
    module procedure step
  end interface
contains
  !> Step once.
  subroutine step(x)
    type(field), intent(inout) :: x !< The state.
    x%val = x%val + 1
  end subroutine
end module
''')
            (root / 'client.f90').write_text('''module Client
  use API, only: advance
contains
  subroutine run(x)
    real :: x
    call advance(x)
  end subroutine
end module
''')
            cli = os.environ['FLINT_NATIVE']
            for source in (HERE.parent / 'tests/fixtures', root):
                expected, actual = root / source.name / 'python', root / source.name / 'native'
                subprocess.run([sys.executable, '-m', 'flint', 'gendoc', source, '-o', expected],
                               cwd=HERE.parent, check=True)
                subprocess.run([cli, 'gendoc', source, '-o', actual], check=True)

                def pages(directory):
                    return {p.name: p.read_bytes() for p in directory.glob('*.rst')}

                self.assertTrue(pages(expected))
                self.assertEqual(pages(expected), pages(actual))

    def test_native_doc_options(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = root / 'src'
            headers = src / 'headers'
            vendor = src / 'vendor'
            headers.mkdir(parents=True)
            vendor.mkdir()
            (vendor / 'bad.f90').write_text('#error excluded\n')
            (src / 'alias.f90').symlink_to(vendor / 'bad.f90')
            (src / 'absent.f90').symlink_to(vendor / 'missing.f90')
            (headers / 'names.h').write_text('#define NAME Step\n')
            (src / 'api.f90').write_text('''#include "names.h"
module API
contains
subroutine NAME()
end subroutine
end module
''')
            (src / 'demo.f90').write_text('''module Demo
use API, only: Step
use library, only: send => transmit
contains
subroutine run()
call Step()
call send()
if (ready()) write(*,*) 1
call write()
end subroutine
subroutine write()
end subroutine
end module
''')
            command = ['gendoc', src, '--exclude', vendor, '--link-format', 'html',
                       '--index', 'contents.rst', '--index-title', 'Résumé', '--call-graphs', 'dot']
            for executable, name in (([sys.executable, '-m', 'flint'], 'py'), ([cli], 'native')):
                result = subprocess.run([*executable, *command, '-j', '2', '-o', root / name,
                                         '--reports', root / name / 'reports'], cwd=HERE.parent,
                                        capture_output=True, text=True)
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertIn('ready: unresolved reference', result.stderr)
                self.assertNotIn('write: unresolved', result.stderr)
            for expected in (root / 'py').rglob('*'):
                if expected.is_file():
                    actual = root / 'native' / expected.relative_to(root / 'py')
                    self.assertEqual(actual.read_bytes(), expected.read_bytes(), expected.name)
            for invalid in ('API.rst', '../outside.rst', 'index.md'):
                result = subprocess.run([cli, *command, '-o', root / 'invalid', '--index', invalid],
                                        capture_output=True)
                self.assertEqual(result.returncode, 2)
                self.assertFalse((root / 'invalid').exists())
            (headers / 'names.h').unlink()
            result = subprocess.run([cli, *command, '-o', root / 'invalid', '--reports', root / 'errors'],
                                    capture_output=True)
            self.assertEqual(result.returncode, 2)
            self.assertIn('names.h', (root / 'errors/parse.log').read_text())

    def test_native_graphs(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            source = root / 'demo.F90'
            source.write_text('''module Demo
private
public :: run
contains
recursive subroutine run()
call work()
call work()
end subroutine
subroutine work()
call run()
call helper()
contains
subroutine helper()
call missing()
end subroutine
end subroutine
end module
subroutine driver()
use Demo, only: start => run
call start()
end subroutine
''')
            for depth, extra in [(1, []), (2, ['--include-private'])]:
                options = ['gendoc', source, '--graph-depth', str(depth), *extra]
                expected, actual = root / f'py{depth}', root / f'native{depth}'
                subprocess.run([sys.executable, '-m', 'flint', *options, '--call-graphs', 'dot',
                                '-o', expected], cwd=HERE.parent, check=True)
                subprocess.run([cli, *options, '--call-graphs=dot', '-o', actual], check=True)
                files = {f.name: f.read_bytes() for f in expected.glob('*.dot')}
                self.assertIn('callees-flint-demo-1run.dot', files)
                self.assertEqual(files, {f.name: f.read_bytes() for f in actual.glob('*.dot')})
                subprocess.run([cli, *options, '--call-graphs', 'd2', '-o', actual], check=True)
                self.assertEqual({f.stem for f in actual.glob('*.d2')}, {Path(f).stem for f in files})
                graph = (actual / 'callees-flint-demo-1run.d2').read_text()
                self.assertIn('m_demo.flint-demo-1run -> m_demo.flint-demo-1work', graph)
                self.assertEqual('helper' in graph, depth == 2)
                self.assertNotIn('missing', graph)
            subprocess.run([cli, 'gendoc', source, '--call-graphs', 'dot', '--graph-depth=0',
                            '-o', root / 'zero'], check=True)
            self.assertFalse(list((root / 'zero').glob('*.dot')))

    def test_native_markup(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            source = root / 'demo.F90'
            source.write_text(r'''!> Example.
module demo
contains
!> See [method](@ref method) and \cite Paper2001.
!!
!! \f{eqnarray*}{
!! x & = & y \\
!! z & = & t
!! \f}
!!
!! \verbatim
!!   |-- root
!!   \unknown
!! \endverbatim
!!
!! \param[in] x Sample.
subroutine advance(x)
real, intent(in) :: x !< Value \f$ |x| \f$.
                      !!
                      !! .. math::
                      !!
                      !!    x^2
end subroutine
!> \namespace method
!! \section method Details
!!
!! | Symbol | Parameter |
!! | --- | --- |
!! | \f$ |x| \f$ | <code>X_SCALE</code> |
end module
''')
            for mode in ('rst', 'doxygen'):
                expected, actual = root / mode, root / ('native-' + mode)
                subprocess.run([sys.executable, '-m', 'flint', 'gendoc', source, '--markup', mode,
                                '-o', expected], cwd=HERE.parent, check=True)
                subprocess.run([cli, 'gendoc', source, '--markup=' + mode, '-o', actual], check=True)
                self.assertEqual((expected / 'demo.rst').read_bytes(), (actual / 'demo.rst').read_bytes())
            for comment in (r'\unknown arg', r'\f$ x', r'\verbatim unclosed'):
                source.write_text(f'!> {comment}\nmodule demo\nend module\n')
                result = subprocess.run([cli, 'gendoc', source, '--markup', 'doxygen', '-o', actual],
                                        capture_output=True, text=True)
                self.assertEqual(result.returncode, 2)
                self.assertIn('Unsupported Doxygen command', result.stderr)

    def test_native_check_docs(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            path = root / 'demo.F90'
            (root / 'outer.h').write_text('#include "inner.h"\n')
            (root / 'inner.h').write_text('#ifdef ENABLE\ninteger :: missing\n#endif\n')
            path.write_text('''!> Demo.
module Demo
#include "outer.h"
private
integer, parameter :: hidden = 1
!>@{ Group description.
real :: first, second
!>@}
real :: third, &
        fourth !< Fourth only.
contains
subroutine run(x, y)
real :: x !< Input.
real :: local
end subroutine
end module
''')
            cli = os.environ['FLINT_NATIVE']
            cmd = [cli, 'check-docs', path, '-DENABLE']
            result = subprocess.run(cmd, text=True, capture_output=True)
            self.assertEqual(result.returncode, 1)
            self.assertEqual(result.stdout.splitlines(), [
                f'{root}/inner.h:2: missing-documentation: variable Demo::missing',
                f'{path}:9: missing-documentation: variable Demo::third'])
            cmd.extend(['--defer-include', root / 'inner.h'])
            result = subprocess.run(cmd, text=True, capture_output=True)
            self.assertEqual(result.stdout.splitlines(), [f'{path}:9: missing-documentation: variable Demo::third'])
            result = subprocess.run([*cmd, '--strict', '--arguments'], text=True, capture_output=True)
            self.assertEqual(result.returncode, 1)
            self.assertIn('variable Demo::hidden', result.stdout)
            self.assertIn('argument Demo::run::y', result.stdout)
            self.assertIn('subroutine Demo::run', result.stdout)
            self.assertIn('5 undocumented API entities', result.stderr)
            path.write_text('module ok\nend module\n')
            self.assertEqual(subprocess.run(cmd, capture_output=True).returncode, 0)
            path.write_text('#include "absent.h"\n')
            self.assertEqual(subprocess.run(cmd, capture_output=True).returncode, 2)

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

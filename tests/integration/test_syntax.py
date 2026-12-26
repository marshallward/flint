import json
import os
import subprocess
import tempfile
from pathlib import Path
import unittest

from fast import Project


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
class SyntaxTests(unittest.TestCase):
    def test_consecutive_operators(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'signs.f90')
            data = b'x=a - -1.0\ny=6./-2.*3.\nz=2.**-2.**2\nx=a-(-1.)\ny=-a*b\nz=a < -b\nx=a + +b\n'
            path.write_bytes(data)
            cmd = [os.environ['FLINT_NATIVE'], 'tag', path]
            trees = subprocess.check_output([*cmd, '--tree', '--compact'], text=True)
            self.assertIn('sub(a, neg(1.0))', trees)
            self.assertIn('mul(div(6., neg(2.)), 3.)', trees)
            self.assertIn('pow(2., neg(pow(2., 2)))', trees)
            self.assertIn('neg(mul(a, b))', trees)
            check = [*cmd, '--json', '--std=f2023', '--strict']
            result = subprocess.run(check, capture_output=True)
            self.assertEqual(result.returncode, 1)
            findings = list(map(json.loads, result.stdout.splitlines()))
            self.assertEqual([f['line'] for f in findings], [1, 2, 3, 7])
            self.assertEqual([data[slice(*f['span'])] for f in findings], [b'-', b'-', b'-', b'+'])
            self.assertTrue(all(f['status'] == 'extension' and not f['allowed'] for f in findings))
            self.assertEqual(subprocess.check_output([*check, '--enable-feature=consecutive-operators']), b'')

    def test_unnamed_main(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'main.f90')

            def run(*args):
                return subprocess.check_output([cli, *args, path], text=True)

            for body, tag, count in [('end', 'P', 1), ('print *, "hello"\nend', 'E', 2),
                                     ('integer i; end program', 'D', 2), ('100 endprogram', 'P', 1)]:
                with self.subTest(body=body):
                    path.write_bytes(b'! comment\r\n  ' + body.encode())
                    self.assertEqual(run('outline'), f'{path}\n2  program (unnamed)\n')
                    self.assertEqual(run('outline', '--flat'), f'{path}:2:3: program (unnamed)\n')
                    self.assertEqual(json.loads(run('index', '--json'))['programs'], 1)
                    rows = list(map(json.loads, run('tag', '--json').splitlines()))
                    self.assertEqual(len(rows), count)
                    self.assertEqual(rows[0]['tag'], tag)
                    self.assertEqual(rows[0]['implicit_program'], {'closing': count})
                    self.assertEqual([r['scope'] for r in rows], [-1]*count)
                    self.assertEqual(rows[-1]['kind'], 'end')
                    self.assertEqual(rows[0]['span'][0], len(b'! comment\r\n  '))
                    self.assertNotIn('name', rows[0])

            for fragment in ('! empty', 'integer :: i', 'block data init\nend', 'subroutine s\nend'):
                path.write_text(fragment)
                self.assertEqual(json.loads(run('index', '--json'))['programs'], 0)
            for closing in ('end', 'end block data init', 'endblockdata'):
                path.write_text(f'block data init\n{closing}\nprint *, 1\nend\n')
                self.assertEqual(run('outline'), f'{path}\n3  program (unnamed)\n')

    def test_unnamed_main_between_external_procedures(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'main.f90')
            path.write_text('''subroutine before
end
interface
    subroutine after
    end
end interface
real :: x
call inner
contains
subroutine inner
    x = x + x + x
end
end
subroutine after
    integer :: x
    x = x + x + x
end
''')

            def run(*args):
                return subprocess.check_output([cli, *args, path], text=True)

            self.assertEqual(run('outline'), f'{path}\n 1  subroutine before\n 3  program (unnamed)\n'
                             ' 3  ├── interface\n 4  │   └── subroutine after\n'
                             '10  └── subroutine inner\n14  subroutine after\n')
            stats = json.loads(run('index', '--extended', '--json'))
            self.assertEqual((stats['programs'], stats['subroutines'], stats['variables']), (1, 4, 2))
            rows = list(map(json.loads, run('tag', '--json').splitlines()))
            self.assertEqual(rows[2]['implicit_program'], {'closing': 13})
            self.assertEqual(rows[2]['closing'], 6)
            self.assertEqual([r['scope'] for r in rows],
                             [0, 1, -3, 3, 4, 3, -3, -3, -3, -3, 10, 10, -3, 0, 14, 14, 14])
            report = subprocess.run([cli, 'format', '--only', 'real-addition-parentheses', path],
                                    capture_output=True, text=True)
            self.assertEqual(report.returncode, 1, report)
            self.assertIn(':11: real-addition-parentheses:', report.stdout)
            self.assertNotIn(':16:', report.stdout)

    def test_prefixed_and_separate_procedures(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'units.f90')
            path.write_text('''module demo
interface
    module subroutine step(x)
        integer :: x
    end subroutine
end interface
interface generic_square
    module procedure square
end interface
contains
module pure integer function square(x)
    integer, intent(in) :: x
    square = x*x
end function
end module
submodule (demo) child
contains
module procedure step
    x = square(x)
end procedure
end submodule
module function
end module
submodule (demo:child) grandchild
contains
subroutine again()
    print *, square(1)
endsubroutine
endsubmodule
''')
            cli = os.environ['FLINT_NATIVE']
            def run(*args):
                return subprocess.check_output([cli, *args, path], text=True)

            tree = run('outline')
            self.assertIn('function square', tree)
            self.assertIn('module function', tree)
            self.assertNotIn('module pure', tree)
            self.assertIn('submodule child\n18  └── procedure step', tree)
            self.assertIn('submodule (demo) child', run('outline', '--flat'))
            stats = json.loads(run('index', '--extended', '--json'))
            self.assertEqual((stats['modules'], stats['submodules'], stats['separate_procedures']), (2, 2, 1))
            self.assertEqual((stats['functions'], stats['subroutines'], stats['dummy_arguments']), (1, 2, 2))
            self.assertEqual([(u.kind, u.name) for u in Project(path).units], [
                ('module', 'demo'), ('subroutine', 'step'), ('function', 'square'),
                ('submodule', 'child'), ('procedure', 'step'), ('module', 'function'),
                ('submodule', 'grandchild'), ('subroutine', 'again')])
            run('format', '--only', 'indentation')
            run('docs', 'generate', '--link-format', 'html', '-o', tmp)
            self.assertIn('square', Path(tmp, 'demo.rst').read_text())
            child = Path(tmp, 'demo@child.rst').read_text()
            self.assertIn('step', child)
            self.assertIn('demo.html#flint-demo-1square', child)
            self.assertIn('demo.html#flint-demo-1square', Path(tmp, 'demo@grandchild.rst').read_text())

    def test_construct_and_scope_ownership(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'nested.f90')
            source = '''subroutine work(x)
    integer :: x, then
    if (x > 0) then
        select case (x)
            case (1)
                local: block
                    integer :: x
                    print *, x
                end block local
            case default
                print *, x
        end select
    else
        if (x < 0) x = then
    end if
end subroutine
'''
            path.write_text(source)
            rows = list(map(json.loads, subprocess.check_output([cli, 'tag', '--json', path]).splitlines()))
            self.assertEqual({r['statement']: r['closing'] for r in rows if 'closing' in r},
                             {1: 16, 3: 15, 4: 12, 6: 9})
            self.assertEqual([r['scope'] for r in rows[5:11]], [1, 6, 6, 6, 1, 1])
            self.assertEqual([r.get('construct', r['scope']) for r in rows[3:]],
                             [3, 4, 4, 6, 6, 6, 4, 4, 4, 3, 3, 3, 1])
            self.assertEqual(rows[12]['kind'], 'branch')
            self.assertEqual(rows[9]['kind'], 'guard')
            cmd = [cli, 'format', '--only', 'indentation', path]
            subprocess.run(cmd, check=True, capture_output=True)
            path.write_text(source.replace('            case default', '        case default'))
            result = subprocess.run(cmd, text=True, capture_output=True)
            self.assertEqual(result.returncode, 1)
            self.assertIn(':10: indentation: expected 12 spaces', result.stdout)
            self.assertEqual(result.stdout.count('indentation:'), 1)

    def test_native_language_extensions(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            path = root / 'demo.F90'

            def run(command, *options, status=0):
                result = subprocess.run([cli, command, path, *options], capture_output=True)
                self.assertEqual(result.returncode, status, result.stderr)
                if status == 2:
                    self.assertIn(b'Q exponent is a nonstandard Fortran extension', result.stderr)
                return result

            for literal in (b'1.23q-01', b'1.5Q2', b'1Q+2', b'.5q0', b'1.q0',
                            b'1.23q-&\r\n        &01', b'1.23&\r\n        &q-01',
                            b'1.23Q&\r\n        &+01'):
                original = b'! header\r\nx=' + literal + b'\r\n'
                path.write_bytes(original)
                self.assertIn(b'demo.F90:2:', run('index', status=2).stderr)
                run('format', '--write', '--no-standard', '--standard', status=2)
                self.assertEqual(path.read_bytes(), original)
                run('format', '--write', '--no-standard')
                self.assertEqual(path.read_bytes(), original.replace(b'x=', b'x = '))

            path.write_bytes(b'x=1.e2+1D-2+1.0_quad+1_quad ! 1Q2\n'
                             b'if (x.eq.q) print *, "1.0q0", 4_"Q", "x&\n&1Q2"\n')
            self.assertEqual(run('lexemes', '--standard').stdout, run('lexemes', '--no-standard').stdout)
            path.write_text('#define VALUE(x) (x + 1.2\\\nQ2)\nx=VALUE(1)\n')
            run('tag', status=2)
            run('tag', '--cpp', status=2)
            self.assertIn(b'"1.2Q2"', run('tag', '--cpp', '--json', '--no-standard').stdout)
            path.write_text('#include "value.h"\nx=VALUE\n')
            for content in ('#define VALUE 1.0q0', 'real, parameter :: VALUE = 1.0Q0'):
                (root / 'value.h').write_text(content + '\n')
                self.assertIn(b'value.h:1:', run('index', '--cpp', status=2).stderr)
                run('index', '--cpp', '--no-standard')
            path.write_text('#if 0\nx=1q2\n#endif\nx=VALUE\n')
            run('index', '--cpp')
            run('index', '-DVALUE=1Q2', status=2)
            run('index', '-DVALUE=1Q2', '--no-standard')

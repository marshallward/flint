import json
import os
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path
import unittest

from generate_states import HERE


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
class FormattingTests(unittest.TestCase):
    def test_cleanup_selection_and_stability(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'sample.f90')
            cli = [os.environ['FLINT_NATIVE'], 'format']
            original = b'\xef\xbb\xbfx=1 \t\r\n \r\n\r\n\r\n! note  \r\nprint *, "  "'
            cases = {
                'trailing-whitespace': b'\xef\xbb\xbfx=1\r\n\r\n\r\n\r\n! note\r\nprint *, "  "',
                'blank-lines': b'\xef\xbb\xbfx=1 \t\r\n \r\n! note  \r\nprint *, "  "',
                'final-newline': original + b'\r\n',
                'assignment-spacing,trailing-whitespace,blank-lines,final-newline':
                    b'\xef\xbb\xbfx = 1\r\n\r\n! note\r\nprint *, "  "\r\n',
            }
            for rules, expected in cases.items():
                with self.subTest(rules=rules):
                    path.write_bytes(original)
                    cmd = [*cli, '--only', rules, path.name]
                    report = subprocess.run(cmd, cwd=tmp, capture_output=True)
                    self.assertEqual(report.returncode, 1, report)
                    for rule in rules.split(','):
                        self.assertIn(f': {rule}:'.encode(), report.stdout)
                    self.assertEqual(path.read_bytes(), original)
                    patch = subprocess.run([*cmd, '--diff'], cwd=tmp, capture_output=True)
                    self.assertEqual(patch.returncode, 1, patch)
                    self.assertTrue(patch.stdout.startswith(b'--- sample.f90'))
                    self.assertEqual(path.read_bytes(), original)
                    if shutil.which('patch'):
                        subprocess.run(['patch', '--batch', '--binary', '--fuzz=0', '-p0'], cwd=tmp,
                                       input=patch.stdout, capture_output=True, check=True)
                        self.assertEqual(path.read_bytes(), expected)
                        path.write_bytes(original)
                    subprocess.run([*cmd, '--write'], cwd=tmp, capture_output=True, check=True)
                    self.assertEqual(path.read_bytes(), expected)
                    self.assertEqual(subprocess.check_output([*cmd, '--diff'], cwd=tmp), b'')

    def test_cleanup_config_and_skip(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            path = root / 'test.F90'
            config = root / 'flint.toml'
            config.write_text('''[format]
rules = ["blank-lines", "trailing-whitespace", "final-newline"]
[format.blank-lines]
max = 0
[format.trailing-whitespace]
fix = true
[format.final-newline]
fix = false
''')
            path.write_bytes(b'#if 0\nx=1  \n\n \n#endif\n\nend')
            cmd = [os.environ['FLINT_NATIVE'], 'format', '--cpp', '--write', path]
            result = subprocess.run([*cmd, '--skip', 'blank-lines'], cwd=tmp, capture_output=True)
            self.assertEqual(result.returncode, 1, result)
            self.assertIn(b':7: final-newline:', result.stdout)
            self.assertEqual(path.read_bytes(), b'#if 0\nx=1\n\n\n#endif\n\nend')
            result = subprocess.run([*cmd, '--skip', 'final-newline'], cwd=tmp, capture_output=True)
            self.assertEqual(result.returncode, 0, result)
            self.assertEqual(path.read_bytes(), b'#if 0\nx=1\n#endif\nend')
            config.write_text('[format.trailing-whitespace]\nfix = false\n')
            path.write_bytes(b'end  \n')
            result = subprocess.run([*cmd, '--only', 'trailing-whitespace'], cwd=tmp, capture_output=True)
            self.assertEqual(result.returncode, 1, result)
            self.assertEqual(path.read_bytes(), b'end  \n')
            for setting in ['max = -1', 'max = 01', 'fix = 1']:
                config.write_text('[format.blank-lines]\n' + setting + '\n')
                self.assertEqual(subprocess.run(cmd, cwd=tmp, capture_output=True).returncode, 2)

    def test_cleanup_line_boundaries(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'test.f90')
            cmd = [os.environ['FLINT_NATIVE'], 'format', '--write', '--only',
                   'trailing-whitespace,blank-lines,final-newline', path]
            for before, after in [(b'', b''), (b'  ', b''), (b'\n\n\n', b'\n'), (b'end  ', b'end\n'),
                                  (b'a\r\nb\nend', b'a\r\nb\nend\n'), (b'\n  ', b'\n'),
                                  (b'\xef\xbb\xbf', b'\xef\xbb\xbf')]:
                with self.subTest(before=before):
                    path.write_bytes(before)
                    subprocess.run(cmd, cwd=tmp, check=True, capture_output=True)
                    self.assertEqual(path.read_bytes(), after)
                    self.assertEqual(subprocess.check_output(cmd, cwd=tmp), b'')
            path.write_bytes(b'#define M \\  \nend  \n')
            result = subprocess.run(cmd, cwd=tmp, capture_output=True)
            self.assertEqual(result.returncode, 1, result)
            self.assertEqual(path.read_bytes(), b'#define M \\  \nend\n')

    def test_equivalent_spellings_in_diagnostics(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'spellings.f90')
            source = '''subroutine work(x)
    class(*) :: x
    integer :: i, selectcase(2), selecttype, doubleprecision
    double precision :: &
        a, b, c
    selectcase(1) = 1
    selecttype = 2
    doubleprecision = 3
    select type (x)
        type is (integer)
            select case (x)
                case (1)
                    print *, a + b + c
            end select
        class default
            print *, selecttype + doubleprecision + selectcase(1)
    end select
    do 10 i=1,3
        print *, i
    10 continue
    print *, i
end
'''
            joined = source.replace('select case', 'selectCase').replace('select type', 'SelectType')
            joined = joined.replace('double precision', 'DoublePrecision').replace('do 10', 'do 010')
            for code in (source, joined):
                path.write_text(code)
                rows = list(map(json.loads, subprocess.check_output([cli, 'tag', '--json', path]).splitlines()))
                self.assertEqual([r['kind'] for r in rows[4:7]], ['assignment'] * 3)
                self.assertEqual([rows[i]['closing'] for i in (7, 9, 16)], [16, 13, 19])
                result = subprocess.run([cli, 'format', '--only', 'indentation,real-addition-parentheses', path],
                                        text=True, capture_output=True)
                self.assertEqual(result.returncode, 1, result.stderr)
                self.assertEqual(result.stdout, f'{path}:13: real-addition-parentheses: 3 terms in an '
                                 'unparenthesized real addition chain\n  print *, a + b + c\n')

    @unittest.skipUnless(shutil.which('patch'), 'requires patch')
    def test_patch_paths_and_diagnostics(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            original = b'x=1  \n'
            decoy = root / 'my'
            decoy.write_bytes(original)
            for name in ('my file.f90', 'my\tfile.f90', 'my"file.f90', 'my\\file.f90'):
                path = root / name
                path.write_bytes(original)
                result = subprocess.run([os.environ['FLINT_NATIVE'], 'format', '--diff', name],
                                        cwd=tmp, capture_output=True)
                self.assertEqual(result.returncode, 1, result)
                self.assertTrue(result.stdout.startswith(b'--- "'))
                self.assertIn(b'trailing-whitespace:', result.stderr)
                subprocess.run(['patch', '--batch', '--binary', '--fuzz=0', '-p0'], cwd=tmp,
                               input=result.stdout, capture_output=True, check=True)
                self.assertEqual(decoy.read_bytes(), original)
                self.assertEqual(path.read_bytes(), b'x = 1  \n')
            result = subprocess.run([os.environ['FLINT_NATIVE'], 'format', '--diff', name],
                                    cwd=tmp, capture_output=True)
            self.assertEqual((result.returncode, result.stdout), (1, b''))
            self.assertIn(b'trailing-whitespace:', result.stderr)
            name = 'my\nfile.f90'
            (root / name).write_bytes(original)
            result = subprocess.run([os.environ['FLINT_NATIVE'], 'format', '--diff', '--write', name],
                                    cwd=tmp, capture_output=True)
            self.assertEqual((result.returncode, result.stdout), (2, b''))
            self.assertEqual((root / name).read_bytes(), original)

    def test_diff_preserves_carriage_returns(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'mixed.f90')
            path.write_bytes(b'x=1\r\r\ny=2')
            result = subprocess.run([cli, 'format', '--only', 'assignment-spacing', '--diff', '--write', path],
                                    check=True, capture_output=True)
            self.assertIn(b'-x=1\r\r\n', result.stdout)
            self.assertIn(b'+x = 1\r\r\n', result.stdout)
            self.assertEqual(result.stdout.count(b'\\ No newline at end of file'), 2)
            self.assertEqual(path.read_bytes(), b'x = 1\r\r\ny = 2')

    def test_spacing_length_guard(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'width.f90')
            full = "x='!" + 'a'*127 + "'"
            fits = "x='" + 'é'*126 + "' ! long comment"
            comment = "x='a' !" + 'b'*505
            data = f"program p\r\ncharacter(150) :: x\r\n{full}\r\n{fits}\r\n{comment}\r\nend program"
            for cli in ([os.environ['FLINT_NATIVE']], [sys.executable, '-m', 'flint']):
                path.write_bytes(data.encode())
                cmd = [*cli, 'format', path, '--only', 'assignment-spacing,line-length']
                for mode in ('--diff', '--write', '--write'):
                    result = subprocess.run([*cmd, mode], cwd=HERE.parent, capture_output=True, text=True)
                    self.assertEqual(result.returncode, 1, result)
                    messages = result.stderr if mode == '--diff' and len(cli) == 1 else result.stdout
                    self.assertIn(':3: statement-length: skipping spacing edits', messages)
                    self.assertIn(':5: line-length: skipping spacing edits', messages)
                    if mode == '--diff':
                        self.assertIn('+x = ', result.stdout)
                        self.assertNotIn("+x = '!", result.stdout)
                        self.assertEqual(path.read_bytes(), data.encode())
                    else:
                        self.assertEqual(path.read_bytes(), data.replace(fits, fits.replace('x=', 'x = ')).encode())

    def test_associate_diagnostic(self):
        source = '''integer :: i
real :: x
associate(i => x, x => i)
  print *, i+i+i
  print *, x+x+x
end associate
associate(x => missing())
  print *, x+x+x
end associate
print *, x+x+x
end
'''
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'sums.f90')
            path.write_text(source)
            result = subprocess.run([os.environ['FLINT_NATIVE'], 'format', '--only',
                                     'real-addition-parentheses', path], text=True,
                                    stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
            self.assertEqual(result.returncode, 1, result.stdout)
            self.assertEqual([int(line.split(':')[1]) for line in result.stdout.splitlines()
                              if 'real-addition-parentheses:' in line], [4, 10])

    def test_format_toml(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            config = root / 'flint.toml'
            source = root / 'demo.f90'
            ignored = root / 'café🌊.f90'
            data = 'subroutine demo\n  x  =  max(a,b)\nend subroutine\n'
            ignored.write_text(data)
            cmd = [os.environ['FLINT_NATIVE'], 'format', '.', '--write']
            for settings in (
                r''' "for\u006Dat" = { 'assignment-spacing'.strict = true, indentation = {width = 0b1_0}, '''
                r'''callable-comma-spacing = {excluded-functions = ["MAX"]}, exclude = ["caf\u00E9\U0001F30A.f90"] }''',
                '''[format.'indentation']
width = +2
continuation-width = 0xA_B
declaration-continuation-width = 0o10
[format]
rules = ["""assignment-\\
           spacing""", 'indentation',]
exclude = [\'\'\'
café🌊.f90\'\'\']
"assignment-spacing".strict = true''',
            ):
                source.write_text(data)
                config.write_bytes(settings.replace('\n', '\r\n').encode())
                result = subprocess.run(cmd, cwd=root, capture_output=True)
                self.assertEqual(result.returncode, 0, result)
                self.assertEqual(source.read_text(), data.replace('  =  ', ' = '))
                self.assertEqual(ignored.read_text(), data)
            for invalid in (
                'format = { rules = [], }', 'format = {}\n[format.indentation]',
                'format.indentation = {}\nformat.indentation.width = 2',
                'format.rules = []\n[format]', 'format.rules = []\nformat."rules" = []',
                '"format.rules" = []', 'format."rules " = []',
                r'format.exclude = ["\uD800"]', r'format.exclude = ["\U00110000"]',
                'format.exclude = ["""unterminated"]', 'format.exclude = ["a\rb"]',
                *('format.indentation.width = ' + v for v in ('+01', '0x', '0b2', '1__2', '2_', '1.0')),
                b'# invalid UTF-8: \xed\xa0\x80',
            ):
                config.write_bytes(invalid if isinstance(invalid, bytes) else invalid.encode())
                result = subprocess.run(cmd, cwd=root, capture_output=True)
                self.assertEqual(result.returncode, 2, (invalid, result))
                self.assertEqual(ignored.read_text(), data)

    def test_format_project_policy(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = root / 'src'
            src.mkdir()
            config = root / 'flint.toml'
            config.write_text('''[format]
rules = ["assignment-spacing", "operator-spacing",
         'callable-comma-spacing', # keep the alignment of operators
]
exclude = ["src/ignored.f90"]
[format.assignment-spacing]
strict = true
do-controls = true
[format.callable-comma-spacing]
excluded-functions = ["MAX"]
''')
            data = 'subroutine demo\n  x  =  a  +  max(b,c)\nend\n'
            source = src / 'example.f90'
            ignored = src / 'ignored.f90'
            for f in (source, ignored):
                f.write_text(data)
            cmd = [os.environ['FLINT_NATIVE'], 'format', '.', '--write']
            subprocess.run([*cmd, '--no-strict'], cwd=src, check=True, capture_output=True)
            self.assertEqual(source.read_text(), data)
            subprocess.run(cmd, cwd=src, check=True, capture_output=True)
            self.assertEqual(source.read_text(), data.replace('  =  ', ' = '))
            self.assertEqual(ignored.read_text(), data)
            (src / 'flint.toml').write_text('[format]\nrules=[]\n')
            subprocess.run(cmd, cwd=src, check=True, capture_output=True)
            self.assertEqual(ignored.read_text(), data)
            subprocess.run([*cmd, '--config', config, '--exclude', source, '--exclude-function', 'min',
                            '--only', 'callable-comma-spacing'], cwd=src, check=True, capture_output=True)
            self.assertEqual(ignored.read_text(), data.replace('b,c', 'b, c'))
            for invalid in ('[bad]', '[format]\nrules=["missing"]', '[format]\nexclude=[1]',
                            '[format.indentation]\nwidth=0', '[format.indentation]\nwidth=true',
                            '[format]\nrules=[]\nrules=[]', '[format]\nexclude=["unfinished"'):
                config.write_text(invalid)
                result = subprocess.run([*cmd, '--config', config], cwd=src, capture_output=True, text=True)
                self.assertEqual(result.returncode, 2, result)
                self.assertIn(str(config), result.stderr)
                self.assertEqual(ignored.read_text(), data.replace('b,c', 'b, c'))

    def test_ordered_diagnostic_batches(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            paths = []
            expected = bytearray()
            for i in range(7):
                path = root / f'unit{i}.f90'
                paths.append(path)
                # Exercise batch boundaries, a record larger than a batch,
                # and workers that produce no findings.
                lines = [f'subroutine s{i}', '    real a,b,c']
                if i % 2 == 0:
                    for j in range(320):
                        code = ' a = b !' + ('x' * 40000 if j == 9 and i == 2 else ' note  ')
                        lines.append(code)
                        expected.extend(f'{path}:{len(lines)}: indentation: expected 4 spaces, found 1\n'
                                        f'  {code}\n'.encode())
                    lines.extend(['    a = a + &', '            b + c'])
                    expected.extend(f'{path}:{len(lines)-1}: real-addition-parentheses: 3 terms in an '
                                    'unparenthesized real addition chain\n  a = a + & b + c\n'.encode())
                path.write_bytes(('\r\n'.join([*lines, 'end']) + '\r\n').encode())
            config = Path(tmp, 'report.toml')
            config.write_text('[format.indentation]\nfix = false\n')
            args = [os.environ['FLINT_NATIVE'], 'format', '--config', config, '--only',
                    'indentation,real-addition-parentheses', *paths]
            for workers, extra in [('1', []), ('4', ['--diff'])]:
                result = subprocess.run([*args, *extra], capture_output=True,
                                        env={**os.environ, 'OMP_NUM_THREADS': workers})
                self.assertEqual(result.returncode, 1)
                self.assertEqual(result.stderr if extra else result.stdout, bytes(expected))
                self.assertEqual(result.stdout if extra else result.stderr, b'')

    def test_format_diagnostics(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            config = root / 'style.toml'
            config.write_text('''[format]
rules = ["indentation", "real-addition-parentheses"]
[format.indentation]
width = 2
continuation-width = 5
declaration-continuation-width = 3
''')
            source = root / 'demo.F90'
            data = b'''module demo
type :: item
  real :: val
end type
real :: a, b, c
contains
subroutine work()
  type(item) :: obj
  integer :: &
     j, k, n
  if (j > 0) &
    call consume(obj%val + a + b, j + k + n, (a + b) + c)
  if (j > 0) then
   n = 1
    call consume( &
      ! comment
      a + b + c)
  endif
#if 0
bad=a+b+c
#endif
end subroutine
subroutine shadow()
  integer :: a,b,c
  print *, a+b+c
end subroutine
end module
'''.replace(b'\n', b'\r\n')
            source.write_bytes(data)
            args = ['format', source, '--config', config, '--write']
            for extra in ([], ['--strict']):
                expected = subprocess.run([sys.executable, '-m', 'flint', *args, *extra], cwd=HERE.parent,
                                          capture_output=True, text=True)
                native = subprocess.run([os.environ['FLINT_NATIVE'], *args, '--cpp', *extra],
                                        capture_output=True, text=True)
                self.assertEqual(expected.returncode, 1, expected.stderr)
                self.assertEqual(native.returncode, 1, native.stderr)
                self.assertEqual(native.stdout, expected.stdout)
                self.assertEqual(native.stdout.count('real-addition-parentheses:'), 2)
                self.assertEqual(source.read_bytes(), data)
            result = subprocess.run([os.environ['FLINT_NATIVE'], *args, '--cpp', '--only',
                                     'real-addition-parentheses,operator-spacing'], capture_output=True)
            self.assertEqual(result.returncode, 1)
            self.assertEqual(source.read_bytes(), data.replace(b'print *, a+b+c', b'print *, a + b + c'))

    def test_keyword_assignments_share_statement_classification(self):
        source = '''program demo
integer :: data, format(2), do, real, i
data i /1/
100 format(i3)
data=1
200 format(i)=data+2
do=3
real=do+1
outer: do i=1,2
    print 100, format(i)
end do outer
end
'''
        expected = source.replace('data=1', 'data = 1').replace('format(i)=data+2', 'format(i) = data + 2')
        expected = expected.replace('do=3', 'do = 3').replace('real=do+1', 'real = do + 1')
        with tempfile.TemporaryDirectory() as tmp:
            cli = os.environ['FLINT_NATIVE']
            path = Path(tmp, 'demo.f90')
            path.write_text(source)
            rows = list(map(json.loads, subprocess.check_output([cli, 'tag', '--json', path]).splitlines()))
            self.assertEqual([r['kind'] for r in rows[2:9]], ['data', 'format'] + ['assignment']*4 + ['do'])
            cmd = [cli, 'format', '--only', 'assignment-spacing,operator-spacing', path]
            subprocess.run([*cmd, '--write'], check=True, capture_output=True)
            self.assertEqual(path.read_text(), expected)
            subprocess.run(cmd, check=True, capture_output=True)

    def test_spacing_uses_expanded_declarations(self):
        cli = os.environ['FLINT_NATIVE']
        source = b'''#define GRID(x) real :: x(2,2)
#define ARRAY field
#define START block
#define FINISH end block
#define PROC(x) real, external :: x
#define TWICE(x) ((x)+(x))
#define NOTHING
subroutine demo
GRID(field)
NOTHING
print *, fi&
&eld(1,2), ARRAY(1,2), TWICE(field(1,2))
START
PROC(field)
print *, field(3,4), ARRAY(3,4), TWICE(field(3,4))
FINISH
print *, field(1,2), max(1,2) ! preserved
#if 0
print *, max(3,4)
#endif
end
'''.replace(b'\n', b'\r\n')
        expected = source.replace(b'(3,4)', b'(3, 4)').replace(b'max(3, 4)', b'max(3,4)')
        expected = expected.replace(b'max(1,2)', b'max(1, 2)')
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'demo.F90')
            for extra in ([], ['--only', 'callable-comma-spacing']):
                path.write_bytes(source)
                cmd = [cli, 'format', '--cpp', *extra, path]
                result = subprocess.run([*cmd, '--write'], capture_output=True)
                self.assertIn(result.returncode, (0, 1), result.stderr)
                self.assertEqual(path.read_bytes(), expected)
                subprocess.run([cli, 'format', '--cpp', '--only', 'callable-comma-spacing', path],
                               check=True, capture_output=True)

    def test_format_spacing(self):
        source = (b'\xef\xbb\xbfsubroutine demo(a, b)\r\n#if 0\r\n  hidden=a+b\r\n#endif\r\n'
                  b'  x=a+b; y=- a**2 ! keep\r\n  call f(a,b,& ! note\r\n'
                  b'    & key = max(a,b))\r\n  print *, "x=a+b"\r\nend')
        formatted = source.replace(b'x=a+b; y=- a', b'x = a + b; y = -a').replace(
            b'f(a,b,', b'f(a, b,').replace(b'key = max(a,b)', b'key=max(a, b)')
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'a file.F90')
            path.write_bytes(source)
            path.chmod(0o640)

            def run(*args, status=0):
                p = subprocess.run([os.environ['FLINT_NATIVE'], 'format', path, '--cpp', '--skip', 'indentation', *args],
                                   capture_output=True)
                self.assertEqual(p.returncode, status, p.stderr)
                return p.stdout

            report = run(status=1)
            for rule in (b'assignment-spacing', b'operator-spacing', b'callable-comma-spacing'):
                self.assertIn(rule, report)
            preview = run('--diff', status=1)
            self.assertIn(b'+  x = a + b; y = -a**2 ! keep\r\n', preview)
            self.assertEqual(path.read_bytes(), source)
            self.assertEqual(run('--diff', '--write'), preview)
            self.assertEqual(path.read_bytes(), formatted)
            self.assertEqual(path.stat().st_mode & 0o777, 0o640)
            self.assertEqual(run('--write'), b'')
            self.assertEqual(run(), b'')

    def test_format_selectors(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'example.F90')
            source = 'real :: h(n,n)\ndo i = 1, n\n  x  =  h(i+1,j)+max(a,b)\n  call f(a,b)\nenddo\n'
            path.write_text(source)
            cmd = [os.environ['FLINT_NATIVE'], 'format', '--write', path]
            self.assertEqual(subprocess.run([*cmd, '--only', 'typo'], capture_output=True).returncode, 2)
            self.assertEqual(path.read_text(), source)
            subprocess.check_output([*cmd, '--only', 'assignment-spacing,operator-spacing',
                                     '--only', 'callable-comma-spacing', '--skip', 'operator-spacing',
                                     '--strict', '--do-controls', '--exclude-function=F'])
            self.assertEqual(path.read_text(), 'real :: h(n,n)\ndo i=1,n\n  x = h(i+1,j)+max(a, b)\n  call f(a,b)\nenddo\n')

    def test_format_physical_lines(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'sample.F90')
            data = ('\ufeffprogram p\r\n \tinteger :: X   \r\n#if 0\nX\t= 1\n#endif\n'
                    'print *, "!\t" ! \tcomment\n'
                    'print *, "' + 'é'*121 + '"\n'
                    'print *, "' + 'é'*122 + '"\n'
                    '!' + 'a'*511 + '\n!' + 'a'*512 + '\nend program p  ').encode()
            path.write_bytes(data)
            names = ['trailing-whitespace', 'statement-length', 'line-length',
                     'mixed-indentation', 'statement-tabs']
            config = Path(tmp, 'flint.toml')
            config.write_text(f'[format]\nrules = {names!r}\n')
            outputs = []
            for cli in ([sys.executable, '-m', 'flint'], [os.environ['FLINT_NATIVE']]):
                cmd = [*cli, 'format', path, '--config', config, '--write']
                if len(cli) == 1:
                    cmd.append('--cpp')
                result = subprocess.run(cmd, cwd=HERE.parent, capture_output=True)
                self.assertEqual(result.returncode, 1, result.stderr)
                outputs.append(result.stdout)
                self.assertEqual(result.stdout.count(b'sample.F90:'), 6)
                for name in names:
                    self.assertIn(f': {name}:'.encode(), result.stdout)
                self.assertIn(b':4: statement-tabs:', result.stdout)
                self.assertIn(b'X\\t= 1', result.stdout)
                self.assertEqual(path.read_bytes(), data)
                result = subprocess.run([*cmd, '--only', 'line-length,statement-length',
                                         '--skip', 'line-length'], cwd=HERE.parent, capture_output=True)
                self.assertEqual(result.returncode, 1, result.stderr)
                self.assertEqual(result.stdout.count(b'sample.F90:'), 1)
                self.assertIn(b':8: statement-length:', result.stdout)
            self.assertEqual(*outputs)

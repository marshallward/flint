"""Opt-in native formatting: report, preview, apply, check the second pass."""
import os
import shutil
from pathlib import Path
import subprocess
import tempfile
import unittest


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'requires native CLI')
class LayoutTests(unittest.TestCase):
    def setUp(self):
        work = tempfile.TemporaryDirectory()
        self.addCleanup(work.cleanup)
        self.root = Path(work.name)
        self.file = self.root / 'input.f90'
        self.config = self.root / 'flint.toml'
        self.config.write_text('')

    def invoke(self, *args, status=0):
        cmd = [os.environ['FLINT_NATIVE'], 'format', *args, self.file.name]
        result = subprocess.run(cmd, cwd=self.root, capture_output=True)
        self.assertEqual(result.returncode, status, result)
        return result

    def check(self, rules, before, after):
        args = ['--only', rules]
        self.file.write_bytes(before.encode())
        self.assertIn(rules.split(',')[0].encode(), self.invoke(*args, status=1).stdout)
        patch = self.invoke(*args, '--diff', status=1).stdout
        self.assertIn(b'@@', patch)
        self.assertEqual(self.file.read_bytes(), before.encode())
        self.invoke(*args, '--skip', rules, '--write')
        self.assertEqual(self.file.read_bytes(), before.encode())
        if shutil.which('patch'):
            subprocess.run(['patch', '--batch', '--binary', '--fuzz=0', '-p0'], cwd=self.root,
                           input=patch, capture_output=True, check=True)
            self.assertEqual(self.file.read_bytes(), after.encode())
            self.file.write_bytes(before.encode())
        self.invoke(*args, '--write')
        self.assertEqual(self.file.read_bytes(), after.encode())
        self.assertEqual(self.invoke(*args, '--diff').stdout, b'')

    def test_fix_veto(self):
        for rule, source in [('align-assignments', 'x=1\nlong=2\n'), ('comma-spacing', 'call f(x,y)\n'),
                             ('keyword-case', 'CALL Foo()\n'), ('split-statements', 'a=1;b=2\n'),
                             ('symbolic-relations', 'x=a.eq.b\n'), ('continuation-indent', 'x=a+ &\nb\n')]:
            with self.subTest(rule=rule):
                self.config.write_text(f'[format]\nrules=["{rule}"]\n[format.{rule}]\nfix=false\n')
                self.file.write_text(source)
                self.assertIn(rule.encode(), self.invoke('--write', status=1).stdout)
                self.assertEqual(self.file.read_text(), source)

    def test_protected(self):
        self.check('assignment-spacing', '! flint: off\nx=1\n! flint: on\n', '! flint: off\nx = 1\n! flint: on\n')
        self.config.write_text('[format]\nprotect=["input.f90:STEP", "input.f90:other"]\n')
        section = ('SUBROUTINE Step  \r\nif(a)then\r\nx=1  \r\n\r\n\r\nendif\r\nend subroutine  \r\n'
                   'subroutine other\r\np=3\r\nend\r\n')
        self.check('assignment-spacing,indentation,blank-lines,trailing-whitespace,keyword-case',
                   section + 'subroutine work\r\ny=2\r\nend\r\n',
                   section + 'subroutine work\r\n    y = 2\r\nend\r\n')
        self.file.write_bytes(section.encode())
        self.invoke('--only', 'assignment-spacing,trailing-whitespace', '--write')
        self.assertEqual(self.file.read_bytes(), section.encode())

    def test_protected_paths(self):
        src = self.root / 'src'
        src.mkdir()
        self.config.write_text('[format]\nprotect=["src/input.f90:step"]\n')
        source = 'subroutine step\n#if 0\nx=1  \n#endif\na=4\nend\n'
        protected = src / self.file.name
        protected.write_text(source)
        self.file.write_text(source)
        cmd = [os.environ['FLINT_NATIVE'], 'format', '--cpp', '--write', '--only',
               'assignment-spacing,trailing-whitespace,callable-comma-spacing', 'input.f90', '../input.f90']
        subprocess.run(cmd, cwd=src, capture_output=True, check=True)
        self.assertEqual(protected.read_text(), source)
        self.assertEqual(self.file.read_text(), source.replace('a=4', 'a = 4').replace('1  ', '1'))

    def test_invalid_protection(self):
        source = 'subroutine step\nx=1\n'
        self.file.write_text(source)
        for entry in ['input.f90:missing', 'input.f90:step', 'input.f90:', 'missing.f90:step', 'step', 'input.f90:1-2']:
            self.config.write_text(f'[format]\nprotect=["{entry}"]\n')
            self.invoke('--only', 'assignment-spacing', '--write', status=2)
            self.assertEqual(self.file.read_text(), source)

    def test_protect_contained_unit(self):
        self.config.write_text('[format]\nprotect=["input.f90:step"]\n')
        body = 'subroutine step\nx=1\ncontains\nsubroutine inner\ny=2\nend\nend subroutine step\n'
        self.check('assignment-spacing', 'module m\ncontains\n' + body + 'subroutine s\nz=3\nend\nend module\n',
                   'module m\ncontains\n' + body + 'subroutine s\nz = 3\nend\nend module\n')

    def test_physical_layout(self):
        self.check('expand-tabs', "\tx\t= 'a\tb' !\t\n", "    x   = 'a\tb' !\t\n")
        self.check('cpp-indent', '  #if A\nx=2\n #endif\n', '#if A\nx=2\n#endif\n')
        self.check('comment-indent', '! a\n! b\n  x=1\n!$omp parallel\n  y=2\n',
                   '  ! a\n  ! b\n  x=1\n!$omp parallel\n  y=2\n')
        self.check('ampersand-spacing', "x=a+    &\n b\nprint *, 'x  &\n&y'\n",
                   "x=a+ &\n b\nprint *, 'x  &\n&y'\n")
        self.check('procedure-blank-line', 'module m\r\ncontains\r\nsubroutine s\r\nend subroutine\r\nend module\r\n',
                   'module m\r\ncontains\r\n\r\nsubroutine s\r\nend subroutine\r\nend module\r\n')
        self.check('block-blank-line', 'if (a) then\nendif\nx=1\n', 'if (a) then\nendif\n\nx=1\n')

    def test_indent_options(self):
        self.config.write_text('[format.indentation]\nindent-cases=false\nflush-labels=true\n'
                               '[format.continuation-indent]\nalign-open=true\n')
        self.check('indentation', 'select case(i)\n    case(1)\nx=1\nend select\n',
                   'select case(i)\ncase(1)\n    x=1\nend select\n')
        self.check('indentation', 'subroutine s\n  10 continue\nend\n', 'subroutine s\n10 continue\nend\n')
        self.check('continuation-indent', 'call f(a, &\nb)\n', 'call f(a, &\n       b)\n')

    def test_indent(self):
        self.config.write_text('[format.indentation]\nwidth=2\n')
        self.check('indentation', '\ufeff  subroutine s\r\nif (a) then\r\n! x\r\n\tx=2\r\nelse\r\nx=3\r\nendif\r\nend',
                   '\ufeffsubroutine s\r\n  if (a) then\r\n! x\r\n    x=2\r\n  else\r\n    x=3\r\n  endif\r\nend')
        self.check('indentation,assignment-spacing,trailing-whitespace', 'subroutine s\nx=1  \nend\n',
                   'subroutine s\n  x = 1\nend\n')

    def test_continuations(self):
        self.config.write_text('[format.indentation]\nwidth=2\n')
        self.check('continuation-indent', 'subroutine s\n x=a+ &\n& b + &\n        c\nend\n',
                   'subroutine s\n x=a+ &\n     & b + &\n        c\nend\n')
        self.check('indentation', 'subroutine s\ninteger :: &\ni\nif (a) &\ncall f()\nend\n',
                   'subroutine s\n  integer :: &\n    i\n  if (a) &\n    call f()\nend\n')
        self.check('continuation-indent', "print *, 'a&\n&  b'\n", "print *, 'a&\n    &  b'\n")

    def test_alignment(self):
        self.check('align-declarations', 'integer :: i\nreal:: x\n\nreal::y\n',
                   'integer :: i\nreal    :: x\n\nreal::y\n')
        self.check('align-assignments,align-comments', 'a=1 ! x\nlonger=22 ! y\n! end\nb=1\n',
                   'a      =1  ! x\nlonger =22 ! y\n! end\nb=1\n')
        self.config.write_text('[format.assignment-spacing]\nstrict=true\n')
        self.check('align-assignments,assignment-spacing', 'a=1\nlonger=22\n', 'a      = 1\nlonger = 22\n')
        self.file.write_text("x=1; y=2\nz=1\n\nx=1\n! gap\nlongname=2\n")
        self.invoke('--only', 'align-assignments', '--diff')

    def test_spacing(self):
        for rule, old, new in [
            ('parenthesis', 'x=f( a, b )', 'x=f(a, b)'),
            ('array', 'x=[ 1,2 ]', 'x=[1,2]'),
            ('slice', 'x=a(1 : 3, : ,a :: 2)', 'x=a(1:3, : ,a::2)'),
            ('logical', 'x=a.and..not.b', 'x=a .and. .not. b'),
            ('named-argument', 'call foo(arg = 1)', 'call foo(arg=1)'),
            ('declaration', 'integer::i\nx=a(::2)', 'integer :: i\nx=a(::2)'),
            ('pointer', 'p=>q', 'p => q'),
            ('comma', 'x=f(a ,b,"c,d")', 'x=f(a, b, "c,d")'),
            ('control', 'if(x) call f(x)', 'if (x) call f(x)'),
            ('component', 'x=a % b', 'x=a%b'),
            ('power', 'x=a ** 2', 'x=a**2'),
            ('concat', 'x="a" // b', 'x="a"//b'),
        ]:
            with self.subTest(rule=rule):
                self.check(rule + '-spacing', old + '\n', new + '\n')
        self.config.write_text('[format.power-spacing]\ncompact=false\nstrict=true\n')
        self.check('power-spacing', 'a=b**  3', 'a=b ** 3')

    def test_keyword_case(self):
        self.check('keyword-case', 'IF (Foo) THEN\nEND IF\n', 'if (Foo) then\nend if\n')
        self.check('intrinsic-case', 'x=SQRT(ABS(x))\n', 'x=sqrt(abs(x))\n')
        self.check('logical-case', 'x=.TRUE..or..False.\n', 'x=.true..or..false.\n')
        self.check('identifier-case', 'subroutine s\nreal :: VaL\nVaL=1\nend\n',
                   'subroutine s\nreal :: val\nval=1\nend\n')
        self.check('keyword-case', "CALL Foo('CALL') ! CALL\nIF(i)=1\nEND\n",
                   "call Foo('CALL') ! CALL\nIF(i)=1\nend\n")
        self.config.write_text('[format.keyword-case]\nuppercase=true\n')
        self.check('keyword-case,indentation', 'subroutine s\ncall Foo()\nend\n',
                   'SUBROUTINE s\n    CALL Foo()\nEND\n')
        self.file.write_text('#define CALL X\ncall Foo()\n')
        self.invoke('--only', 'keyword-case', '--diff')

    def test_split_calls(self):
        self.config.write_text('[format.split-calls]\nwidth=22\n')
        self.check('split-calls,comma-spacing', "call run(alpha,f(a,b),'x,y') ! note\r\n",
                   "call run(alpha, &\r\n        f(a, b), &\r\n        'x,y') ! note\r\n")
        self.file.write_text("call f('one very long literal', x)\n")
        self.invoke('--only', 'split-calls', '--diff')

    def test_wrap_and_align(self):
        self.check('continuation-indent,comment-indent', 'x=a+ &\n! b\nb\n', 'x=a+ &\n        ! b\n        b\n')
        self.config.write_text('[format.split-expressions]\nwidth=20\n[format.split-declarations]\nwidth=20\n'
                               '[format.split-arguments]\nwidth=20\n')
        self.check('split-expressions,intrinsic-case', 'x=abcdefgh+ABS(y)+cdefg\n',
                   'x=abcdefgh+ &\n        abs(y)+ &\n        cdefg\n')
        self.check('split-declarations', 'integer :: aaaa, bbbb, cccc\n',
                   'integer :: aaaa, &\n    bbbb, &\n    cccc\n')
        self.check('split-arguments', 'x=foo(aaaa, bbbb, cccc)\n', 'x=foo(aaaa, &\n        bbbb, &\n        cccc)\n')
        self.check('align-attributes', 'real, intent(in) :: x\ninteger, intent(in) :: y\n',
                   'real   , intent(in) :: x\ninteger, intent(in) :: y\n')
        self.check('align-initializers', 'integer :: x=1\ninteger :: long=2\n',
                   'integer :: x    =1\ninteger :: long =2\n')

    def test_organization(self):
        self.check('sort-use', 'use zoo\r\nuse Alpha\r\nuse beta\r\n! gap\r\nuse A\r\n',
                   'use Alpha\r\nuse beta\r\nuse zoo\r\n! gap\r\nuse A\r\n')
        self.check('sort-only', 'use m, only: zoo, A,cd ! order\nuse n, only: z, a=>b\n',
                   'use m, only: A, cd,zoo ! order\nuse n, only: z, a=>b\n')
        self.check('declaration-blank-line', 'integer :: a\nreal :: b\na=1\n', 'integer :: a\nreal :: b\n\na=1\n')

    @unittest.skipUnless(shutil.which('gfortran'), 'requires GNU Fortran')
    def test_compile_and_run(self):
        self.file.write_text("""program Test
use iso_fortran_env, only: real64, int32
implicit none
integer i
real(real64) :: X(3)
X=[1,2,3]; i=2
if(X(i).gt.0)THEN
print *, 'Literal  ; ! &', SUM(X(1 : i)),i
endif
print *, 'off  '  ! keep
end
""")

        def run():
            subprocess.run(['gfortran', '-std=f2018', '-fcheck=all', self.file.name, '-o', 'test'],
                           check=True, cwd=self.root)
            return subprocess.check_output([self.root / 'test'], cwd=self.root)

        before = run()
        rules = ('indentation,keyword-case,identifier-case,intrinsic-case,assignment-spacing,comma-spacing,'
                 'split-statements,sort-only,declaration-separator,explicit-end,slice-spacing,control-spacing,'
                 'compound-keywords,symbolic-relations,operator-spacing')
        self.invoke('--only', rules, '--write')
        self.assertIn('end program Test', self.file.read_text())
        self.assertEqual(before, run())
        self.invoke('--only', rules, '--diff')

    def test_symbolic_relations(self):
        self.check('symbolic-relations', "if(a.EQ.b.and.c.ne.d) print *,'.gt.' ! .lt.\n",
                   "if(a==b.and.c/=d) print *,'.gt.' ! .lt.\n")
        self.check('symbolic-relations,operator-spacing', 'ok=a.le.b\n', 'ok=a <= b\n')
        self.file.write_text('interface operator(.eq.)\nend interface\n')
        self.invoke('--only', 'symbolic-relations', '--diff')

    def test_normalization(self):
        self.check('declaration-separator,align-declarations,declaration-blank-line',
                   'integer :: i\nreal x\nx=1\n', 'integer :: i\nreal    :: x\n\nx=1\n')
        self.check('explicit-end', 'subroutine Foo()\nend', 'subroutine Foo()\nend subroutine Foo')
        self.check('compound-keywords', 'if (a) then\nELSEIF (b) then\nENDIF\n', 'if (a) then\nELSE IF (b) then\nEND IF\n')
        self.check('compound-keywords,keyword-case', 'IF (a) THEN\nENDIF\n', 'if (a) then\nend if\n')
        self.check('declaration-separator', 'integer i,j\nreal a(2)\nreal function f()\nend\n',
                   'integer :: i,j\nreal :: a(2)\nreal function f()\nend\n')

    def test_split_statements(self):
        self.check('split-statements', 'x='+'1'*70+';y='+'2'*70+'\n',
                   'x='+'1'*70+'\ny='+'2'*70+'\n')
        self.check('split-statements,align-assignments', '  a=1; b=2\n  long=3\n',
                   '  a    =1\n  b    =2\n  long =3\n')
        self.check('split-statements', "  x=';'; y=1;z=3 ! ;\r\n", "  x=';'\r\n  y=1\r\n  z=3 ! ;\r\n")
        self.check('split-statements,indentation', 'subroutine s\nif (a) then;x=2;endif\nend',
                   'subroutine s\n    if (a) then\n        x=2\n    endif\nend')

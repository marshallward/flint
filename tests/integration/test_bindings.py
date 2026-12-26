import json
import os
import subprocess
import tempfile
from pathlib import Path
import unittest


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
class BindingsTests(unittest.TestCase):
    def test_declared_arrays_and_procedures_in_expressions(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'objects.f90')
            source = '''subroutine demo(a, b, f, g)
    double precision A(2,2), b(2,2)
    procedure(real) :: f
    real, external :: g
    real, intrinsic :: max
    print *, a(1,2), b(2,1), f(1,2), g(1,2), max(1.,2.)
contains
    subroutine inner(a, f)
        procedure(real) :: a
        real :: f(2,2)
        print *, a(2,1), f(2,1)
    end subroutine
end subroutine
'''
            path.write_text(source)
            rows = list(map(json.loads, subprocess.check_output([cli, 'tag', '--json', path]).splitlines()))
            self.assertEqual([e['name'] for e in rows[1]['entities']], ['A', 'b'])
            cmd = [cli, 'format', '--only', 'callable-comma-spacing', path]
            subprocess.run([*cmd, '--write'], check=True, capture_output=True)
            expected = source.replace('f(1,2), g(1,2), max(1.,2.)', 'f(1, 2), g(1, 2), max(1., 2.)')
            self.assertEqual(path.read_text(), expected.replace('a(2,1)', 'a(2, 1)'))
            subprocess.run(cmd, check=True, capture_output=True)

    def test_component_names_do_not_hide_host_calls(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'component.f90')
            source = '''subroutine work
    type :: t
        integer :: max
    end type
    block
        integer :: max(2,2)
        print *, max(1,2)
    end block
    print *, max(3,4)
end
'''
            path.write_text(source)
            subprocess.run([cli, 'format', '--only', 'callable-comma-spacing', '--write', path],
                           check=True, capture_output=True)
            self.assertEqual(path.read_text(), source.replace('max(3,4)', 'max(3, 4)'))

    def test_block_subscripts_are_not_call_edges(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            path = root / 'demo.f90'
            path.write_text('''module demo
contains
integer function sample(i,j)
    integer :: i,j
    sample = i+j
end function
subroutine run()
    block
        real :: SAMPLE(2,2), buffer(2,2)
        block
            print *, sample(1,2), Buffer(1,2)
        end block
    end block
end subroutine
end module
''')
            cmd = [cli, 'docs', 'generate', path, '-o', root / 'docs']
            result = subprocess.run(cmd, check=True, capture_output=True, text=True)
            self.assertNotIn('unresolved reference', result.stderr)
            page = root / 'docs/demo.rst'
            self.assertNotIn('Calls into', page.read_text())
            path.write_text(path.read_text().replace('end subroutine', '    print *, sample(1,2)\nend subroutine'))
            subprocess.run(cmd, check=True, capture_output=True)
            self.assertIn('Calls into\n     `sample <flint-demo-1sample_>`__', page.read_text())

    def test_block_shadowing(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'shadow.f90')
            path.write_text('''subroutine work(arg)
    integer :: arg
    local: block
        real :: arg
        arg = arg + arg + arg
    end block local
    arg = arg + arg + arg
end subroutine
''')
            cli = os.environ['FLINT_NATIVE']
            records = list(map(json.loads, subprocess.check_output([cli, 'tag', '--json', path]).splitlines()))
            self.assertEqual(records[2]['closing'], 6)
            self.assertEqual([r['scope'] for r in records], [0, 1, 1, 3, 3, 3, 1, 1])
            stats = json.loads(subprocess.check_output([cli, 'index', '--extended', '--json', path]))
            self.assertEqual((stats['dummy_arguments'], stats['variables']), (1, 1))
            issues = subprocess.run([cli, 'format', '--only', 'real-addition-parentheses', path],
                                    capture_output=True, text=True)
            self.assertEqual(issues.returncode, 1)
            self.assertIn(':5: real-addition-parentheses:', issues.stdout)
            self.assertNotIn(':7:', issues.stdout)
            docs = subprocess.run([cli, 'docs', 'check', '--arguments', path], capture_output=True, text=True)
            self.assertEqual(docs.returncode, 1)
            self.assertEqual(docs.stdout.count('argument work::arg'), 1)

    def test_included_declaration_shadowing(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = root / 'm.F90'
            src.write_text('''module m
integer :: x
contains
subroutine run
#define DECL real(8)
#include "wrapper.h"
print *, x+1
associate (y => x)
#include "body.inc"
print *, y, [(x+i,i=1,3)]
end associate
end subroutine
subroutine sibling
print *, x+1
end subroutine
subroutine another
#undef DECL
#define DECL logical
#include "wrapper.h"
print *, x
end subroutine
end module
''')
            (root / 'wrapper.h').write_text('#include "local.inc"\n')
            local = root / 'local.inc'
            local.write_text('DECL :: x\ninteger :: i\n')
            (root / 'body.inc').write_text('print *, y\n')
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--cpp', '--json', src]

            def rows(*args):
                return {r['line']: r['expressions'] for r in
                        map(json.loads, subprocess.check_output([*cmd, *args]).splitlines())}

            def node(e):
                return e['tree']['nodes'][e['tree']['root']-1]

            typed = rows('--types')
            self.assertEqual(node(typed[7][0])['type'], {'category': 'real', 'kind': '8', 'rank': 0})
            self.assertEqual(node(typed[14][0])['type']['category'], 'integer')
            self.assertEqual(node(typed[20][0])['type']['category'], 'logical')
            self.assertEqual(node(typed[10][0])['associate_token'], typed[8][0]['associate_token'])
            self.assertEqual(node(typed[10][0])['type']['kind'], '8')
            self.assertEqual(rows('--types', '-L', '10')[10], typed[10])
            self.assertEqual(node(rows('--types', '--exclude', local)[7][0])['type']['category'], 'integer')
            plain = rows('--tree')
            for line, regions in typed.items():
                for e in regions:
                    for n in e['tree']['nodes']:
                        n.pop('type', None)
                        n.pop('associate_token', None)
                        if 'index_token' in n:
                            self.assertEqual(e['tokens'][n.pop('index_token')-e['first']], 'i')
                self.assertEqual(regions, plain[line])

    def test_fortran_include_types(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = root / 'main.f90'
            src.write_text("program main\ninclude 'local.inc'\nprint *, obj, obj%a(1), v(2)\nend\n")
            (root / 'local.inc').write_text(
                'type :: Box\nreal :: a(3)\nend type\ntype(Box) :: obj\ninteger :: v(2)\n')
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--types', '-L', '3', src]
            text = subprocess.check_output(cmd, text=True)
            self.assertIn('obj : type(Box)', text)
            self.assertIn('component : real', text)
            self.assertIn('reference[data] : integer', text)
            output = json.loads(subprocess.check_output([*cmd, '--json']))
            self.assertEqual(output['expressions'][0]['tree']['nodes'][0]['type']['name'], 'Box')

    def test_associate_scopes(self):
        source = '''program example
integer :: x, i
real(8) :: a(3)
outer: associate (X => a(i), y => x+1, v => a(1:3))
  print *, x, y, v(i)
  associate (x => x+1.0_8)
    print *, x
    block
      logical :: x
      print *, x
    end block
    print *, x
  end associate
  print *, x
end associate outer
print *, x
associate (x => missing(i))
  print *, x+1
end associate
associate (x => coarray[1])
  print *, x
end associate
end program
'''
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'alias.f90')
            path.write_text(source)
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--types', path]
            def rows(*options):
                lines = subprocess.check_output([*cmd, '--json', *options]).splitlines()
                return {r['line']: r['expressions'] for r in map(json.loads, lines)}
            def root(e):
                return e['tree']['nodes'][e['tree']['root']-1]
            data = rows()
            x, y, v = data[4]
            self.assertEqual([e['associate_name'] for e in data[4]], ['X', 'y', 'v'])
            self.assertEqual(x['tokens'], ['a', '(', 'i', ')'])
            self.assertEqual(root(y)['type']['category'], 'integer')
            self.assertEqual(root(v)['type']['rank'], 1)
            self.assertEqual(root(data[5][2])['type'], {'category': 'real', 'kind': '8', 'rank': 0})
            self.assertEqual(root(data[5][2])['binding'], 'data')
            self.assertEqual(root(data[5][0])['associate_token'], x['associate_token'])
            inner = data[6][0]
            self.assertEqual(inner['tree']['nodes'][0]['associate_token'], x['associate_token'])
            for line in [7, 12]:
                self.assertEqual(root(data[line][0])['associate_token'], inner['associate_token'])
            self.assertEqual(rows('-L', '12')[12], data[12])
            self.assertEqual(root(data[10][0])['type']['category'], 'logical')
            self.assertNotIn('associate_token', root(data[10][0]))
            self.assertEqual(root(data[14][0])['associate_token'], x['associate_token'])
            self.assertEqual(root(data[16][0])['type']['category'], 'integer')
            self.assertNotIn('associate_token', root(data[16][0]))
            self.assertEqual(root(data[18][0])['type']['category'], 'unknown')
            self.assertEqual(root(data[20][0])['kind'], 'coindexed')
            self.assertEqual(root(data[21][0])['type']['category'], 'unknown')
            self.assertEqual(root(data[21][0])['associate_token'], data[20][0]['associate_token'])
            self.assertEqual(path.read_text(), source)

    def test_use_and_import_visibility(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / 'provider.f90').write_text('''module provider
real :: exported
integer, parameter :: extent=3
end module
''')
            path = root / 'client.f90'
            path.write_text('''module host
use, non_intrinsic :: provider, only: via => exported
integer :: x, y, operator, formatted
interface
subroutine isolated(a)
integer :: a(x)
end subroutine
subroutine named(a,b)
import :: x
integer :: a(x), b(y)
end subroutine
module subroutine inherited(a)
integer :: a(y)
end subroutine
end interface
contains
subroutine inner()
import, only: X
import, only: via
print *,x,y,via
end subroutine
subroutine hidden()
import, none
print *,x,y,via
end subroutine
subroutine full()
import, all
print *,x,y,via
end subroutine
subroutine generics()
use ops, only: operator(+), read(formatted), operator(.op.)=>operator(.other.)
print *,operator,formatted
end subroutine
end module
module callbacks
use provider, only: extent
abstract interface
subroutine allowed(a)
import :: extent
real :: a(extent)
end subroutine
subroutine excluded(b)
real :: b(extent)
end subroutine
end interface
end module
''')
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--types', '--grammar', '--json']
            for source, via in [(path, 'unknown'), (root, 'real')]:
                rows = {r['line']: r for r in map(json.loads, subprocess.check_output(
                    [*cmd, source]).splitlines()) if r['path'] == str(path)}

                def categories(line):
                    return [e['tree']['nodes'][e['tree']['root']-1]['type']['category']
                            for e in rows[line]['expressions']]

                self.assertEqual(categories(6), ['unknown'])
                self.assertEqual(categories(10), ['integer', 'unknown'])
                self.assertEqual(categories(13), ['integer'])
                self.assertEqual(categories(20), ['integer', 'unknown', via])
                self.assertEqual(categories(24), ['unknown'] * 3)
                self.assertEqual(categories(28), ['integer', 'integer', via])
                self.assertEqual(categories(32), ['integer', 'integer'])
                self.assertEqual(categories(40), ['integer' if source == root else 'unknown'])
                self.assertEqual(categories(43), ['unknown'])
                for line in (9, 18, 19, 23, 27):
                    self.assertEqual(rows[line]['grammar']['rule'], 870)
                    self.assertTrue(rows[line]['grammar']['complete'])
                self.assertEqual([p.get('rule') for p in rows[31]['grammar']['parts']],
                                 [None, None, 1508, 1509, 1411, 1414, 1415])

            path.write_text('''subroutine probe()
use :: m, only:
use m, only => original
use m, only: broken =>
use, intrinsic m
import
import, only:
import, none, extra
import ::
end
''')
            rows = list(map(json.loads, subprocess.check_output([*cmd, path]).splitlines()))
            self.assertEqual([r['grammar']['complete'] for r in rows[1:-1]],
                             [True, True, False, False, True, False, False, False])

    def test_initializer_and_function_bindings(self):
        with tempfile.TemporaryDirectory() as tmp:
            api = Path(tmp, 'api.f90')
            src = Path(tmp, 'run.f90')
            api.write_text('''module api
real, parameter :: x=1., y=2., z=3.
contains
pure real function if(i,j)
integer, intent(in) :: i,j
if=i+j
end
end module
''')
            src.write_text('''subroutine run
use api
real, parameter :: w=x+y+z
real, external :: f
real g
external g
integer, external :: h
print *, x+y+z
print *, f(1,2)+x+y
print *, g(1,2)+x+y
print *, if(1,2)+x+y
print *, h(1,2)+1+2
if (x>0) print *, if(3,4)
end
''')
            for files in ([api, src], [src, api]):
                result = subprocess.run([os.environ['FLINT_NATIVE'], 'format', '--diff', '--only',
                                         'callable-comma-spacing,real-addition-parentheses', *files],
                                        capture_output=True, text=True)
                self.assertEqual(result.returncode, 1, result.stderr)
                self.assertEqual([int(line.split(':')[1]) for line in result.stderr.splitlines()
                                  if 'real-addition-parentheses:' in line], [3, 8, 9, 10, 11])
                self.assertIn('+print *, if(1, 2)+x+y', result.stdout)
                self.assertIn('+if (x>0) print *, if(3, 4)', result.stdout)

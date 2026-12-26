import json
import os
import subprocess
import tempfile
from pathlib import Path
import unittest


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
class SemanticsTests(unittest.TestCase):
    def test_expression_types(self):
        source = '''module fields
integer, parameter :: wp=8
type :: point
  real(kind=wp), dimension(3) :: coords
end type
type(point) :: points(10)
contains
subroutine check(i)
integer :: i, indices(2)
real(4) :: a(10, max(1,3))
logical :: coords
x = points(i)%coords(:)
x = points(:)%coords(i)
x = points(i)%coords(i) + 1.0_wp
x = a(indices,i) * 2
x = a(:,i) > 0.0
x = a(i,i) + 1.d0
x = missing%coords
x = .true. .and. .false.
x = external_fn(i)
end subroutine
end module
'''
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'types.f90')
            path.write_text(source)
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--tree', '--json', path]
            raw = subprocess.check_output(cmd).splitlines()
            typed = subprocess.check_output([*cmd, '--types']).splitlines()
            self.assertEqual(len(raw), len(typed))
            roots = []
            for line, original in zip(typed, raw):
                record = json.loads(line)
                for region in record['expressions']:
                    tree = region['tree']
                    if region['role'] == 'rhs':
                        root = tree['nodes'][tree['root']-1]['type']
                        roots.append((root['category'], root.get('kind'), root.get('rank')))
                    for node in tree['nodes']:
                        node.pop('type', None)
                        if node.get('binding') == 'intrinsic':
                            self.assertEqual(region['tokens'], ['max', '(', '1', ',', '3', ')'])
                            self.assertEqual(node.pop('argument_status'), 'valid')
                            node['binding'] = 'unresolved'
                self.assertEqual(record, json.loads(original))
            self.assertEqual(roots, [
                ('real', 'wp', 1), ('real', 'wp', 1), ('real', 'wp', 0),
                ('real', '4', 1), ('logical', 'default', 1), ('real', None, 0),
                ('unknown', None, None), ('logical', 'default', 0), ('unknown', None, None)])

    def test_mixed_numeric_defaults(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'mixed.f90')
            path.write_text('''program demo
integer :: n
real :: dt
complex :: z
print *, n*dt, dt*n, n+dt, dt+n, n/z, z/n, n**dt, dt**n
call take(n*dt)
contains
subroutine take(x)
real :: x
end subroutine
end program
''')
            for source in (path, path.parent):
                for flag, expected in [('-fdefault-real-8', 8), ('-fdefault-integer-8', 4)]:
                    cmd = [os.environ['FLINT_NATIVE'], 'tag', '--kind-values', flag, source]
                    rows = list(map(json.loads, subprocess.check_output(cmd).splitlines()))
                    types = [t['nodes'][t['root']-1]['type'] for r in rows if r['kind'] == 'print'
                             for t in (e['tree'] for e in r['expressions'])]
                    self.assertEqual([t['kind_value'] for t in types], [expected]*8)
                    self.assertEqual([r['argument_status'] for r in rows if r['kind'] == 'call'], ['valid'])

    def test_assignment_checks(self):
        with tempfile.TemporaryDirectory() as tmp:
            app = Path(tmp, 'client.f90')
            lib = Path(tmp, 'provider.f90')
            lib.write_text('''module m
private
type, public :: t
integer n
contains
procedure, private :: set => put
generic :: assignment(=) => set
end type
contains
subroutine put(x,n)
class(t), intent(in out) :: x
integer, intent(in) :: n
x%n=n
end subroutine
end module
''')
            app.write_text('''program p
use m, only: t
type(t) x
integer, pointer :: ptr
integer, target :: n
x=1
if (.true.) x%n=2
ptr=>n
n=.false.
x=.false.
end
''')
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--assignments', '--dependency', lib, app]
            rows = list(map(json.loads, subprocess.check_output(cmd).splitlines()))
            self.assertEqual([r['line'] for r in rows], [6, 7, 8, 9, 10])
            self.assertEqual([r['status'] for r in rows], ['valid', 'valid', 'unchecked', 'invalid', 'unknown'])
            self.assertGreater(rows[0]['project_subroutine'], 0)
            self.assertTrue(rows[2]['pointer'])
            self.assertEqual(rows[3]['reason'], 'types')
            self.assertEqual(rows[4]['reason'], 'dispatch')

    def test_implied_do_types(self):
        source = '''integer(8) :: i
integer :: j,n
x = [i, (I**2,i=1,n), i]
x = [((I+j,integer(kind=4) :: i=1,J),j=1,n)]
x = [(i,integer :: i=1,n), (i,integer :: i=1,n)]
x = i
print *, (i,i=1,n)
'''
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'scopes.f90')
            path.write_text(source)
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--types', path]
            rows = [json.loads(line) for line in subprocess.check_output([*cmd, '--json']).splitlines()]
            self.assertEqual([r['role'] for r in rows[-1]['expressions']],
                             ['output','loop_variable','loop_start','loop_end'])
            def indices(row):
                tree = row['expressions'][0]['tree']
                nodes = tree['nodes']
                controls = [node['token'] for node in nodes if node['kind'] == 'control']
                return [(node['type'].get('kind'), controls.index(node['index_token'])
                         if 'index_token' in node else None) for node in nodes
                        if node['kind'] == 'name' and 'type' in node]
            self.assertEqual(indices(rows[2]), [('8', None), ('8', 0), ('default', None), ('8', None)])
            self.assertEqual(indices(rows[3]), [('4', 0), ('default', 1), ('default', 1), ('default', None)])
            self.assertEqual(indices(rows[4]), [('default', 0), ('default', None),
                                                ('default', 1), ('default', None)])
            self.assertEqual(indices(rows[5]), [('8', None)])
            output = subprocess.check_output([*cmd, '-L', '3'], text=True)
            self.assertIn('array : integer(8) rank=1', output)
            self.assertIn('I : integer(8) [index]', output)

    def test_standalone_shapes(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            provider = root / 'arrays.f90'
            provider.write_text('''module arrays
dimension :: a(max(1,2),4), b([2,3,4])
real :: a,b,c,d,e,f,g
allocatable :: c(:,:), f
pointer d(:)
target :: e(1:4,5)[*], g
codimension :: g[*]
contains
subroutine show()
print *, a,b,c,d,e,f,g,a(1,2),d(1)
block
integer :: a
print *, a
end block
end subroutine
end module
''')
            client = root / 'client.f90'
            client.write_text('''program client
use arrays, only: a,b,c,d,e,f,g
print *, a,b,c,d,e,f,g,a(1,2),d(1)
end program
''')
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--json', '--grammar']

            def read(source, mode='--access'):
                return {(r['path'], r['line']): r for r in map(
                    json.loads, subprocess.check_output([*cmd, mode, source]).splitlines())}

            def roots(row):
                return [e['tree']['nodes'][e['tree']['root']-1] for e in row['expressions']]

            local = read(provider)
            linked = read(root)
            for row in (local[str(provider), 10], linked[str(provider), 10], linked[str(client), 3]):
                nodes = roots(row)
                self.assertEqual([n['type']['rank'] for n in nodes], [2,3,2,1,2,0,0,0,0])
                self.assertEqual([n['binding'] for n in nodes[-2:]], ['data', 'data'])
            self.assertEqual(roots(local[str(provider), 10])[0]['declaration_token'],
                             local[str(provider), 3]['entities'][0]['token'])
            self.assertEqual(roots(local[str(provider), 13])[0]['type']['rank'], 0)
            for line, rules in [(2, [None,814,None,814]), (4, [833,814,833]), (5, [857,814]),
                                (6, [863,814,809,863]), (7, [838,809])]:
                grammar = local[str(provider), line]['grammar']
                self.assertTrue(grammar['complete'])
                self.assertEqual([p.get('rule') for p in grammar['parts']], rules)

            client.write_text('''subroutine probe()
real :: a
dimension a(f(n),2)
f(i)=i+1
print *, a(1,2)
end subroutine
''')
            rows = read(client, '--tree')
            self.assertTrue(rows[str(client), 4]['header']['candidate'])
            self.assertEqual(roots(rows[str(client), 5])[0]['binding'], 'data')

    def test_vector_bound_rank(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            provider = root / 'shapes.f90'
            provider.write_text('''module shapes
real :: a([2,3]), b([1,2]:4), c(0:[2,3]), d([1,2]:[5,6])
real :: empty([integer::]), legacy((/2,3,4/)), grouped(([1,-2,+3]))
real :: mismatch([1]:[1,2]), implied([(j,j=1,3)]), unresolved([extents])
real, dimension([2,3]) :: shared, override(10), many(2,3,4,5,6)
real :: ordinary(size([1,2])), nested([1,[2,3]])
contains
subroutine show(q)
real :: q([1,2]:)
print *, a,b,c,d,empty,legacy,grouped,mismatch,implied,unresolved,shared,override,many,ordinary,nested,q
end subroutine
end module
''')
            client = root / 'client.f90'
            client.write_text('''program client
use shapes, only: a, shared, empty, nested
print *, a, shared, empty, nested
end program
''')
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--types', '--grammar', '--json']

            def rows(source):
                return {(r['path'], r['line']): r for r in map(
                    json.loads, subprocess.check_output([*cmd, source]).splitlines())}

            def ranks(row):
                return [e['tree']['nodes'][e['tree']['root']-1]['type'].get('rank')
                        for e in row['expressions']]

            local = rows(provider)
            decl = local[str(provider), 2]
            self.assertEqual(ranks(decl), [1, 1, 0, 0, 1, 1, 1])
            for entity in decl['entities']:
                self.assertEqual(entity['shape']['vector_rule'], 818)
                self.assertEqual(len(entity['shape']['dimensions']), 1)
            self.assertEqual(local[str(provider), 9]['entities'][0]['shape']['vector_rule'], 821)
            # [(j,j=1,3)] supplies three bounds. The adjacent mismatched
            # and unresolved bound vectors still have unknown rank.
            expected = [2, 2, 2, 2, 0, 3, 3, None, 3, None, 2, 1, 5, 1, 3, 2]
            self.assertEqual(ranks(local[str(provider), 10]), expected)
            linked = rows(root)
            self.assertEqual(ranks(linked[str(provider), 10]), expected)
            self.assertEqual(ranks(linked[str(client), 3]), [2, 2, 0, 3])

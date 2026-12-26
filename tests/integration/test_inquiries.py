import json
import os
import subprocess
import tempfile
from pathlib import Path
import unittest


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
class InquiriesTests(unittest.TestCase):
    def test_inquiry_arguments(self):
        cases = {
            'present(a=x)': 'valid', 'present(other)': 'valid', 'present(proc)': 'valid',
            'present((x))': 'invalid optional_dummy', 'present(x(1))': 'invalid optional_dummy',
            'present(i)': 'invalid optional_dummy', 'present(1)': 'invalid optional_dummy',
            'present(undecided)': 'unknown optional_dummy', 'present()': 'invalid association',
            'allocated(a)': 'valid', 'allocated(array=a)': 'valid', 'allocated(scalar=s)': 'valid',
            'allocated(box%values)': 'valid', 'allocated(a(:))': 'invalid allocatable_required',
            'allocated((a))': 'invalid allocatable_required', 'allocated(1)': 'invalid allocatable_required',
            'allocated(array=s)': 'invalid allocated_rank', 'allocated(scalar=a)': 'invalid allocated_rank',
            'allocated(p)': 'invalid allocatable_required', 'allocated(missing)': 'unknown allocatable_required',
            'associated(p)': 'unknown pointer_status', 'associated(target=y,pointer=p)': 'unknown pointer_status',
            'associated(p,z)': 'unknown pointer_status', 'associated(1)': 'invalid pointer_required',
            'associated(a)': 'invalid pointer_required', 'associated(p,1)': 'invalid target_required',
            'associated(p,i)': 'invalid target_required', 'associated(p,v)': 'invalid target_rank',
            'associated(p,n)': 'invalid target_type', 'associated(p,w)': 'invalid target_kind',
            'associated(pv,v([1]))': 'invalid target_required', 'associated(pv,v(:))': 'unknown pointer_status',
            'associated(p,v(1))': 'unknown pointer_status',
            'kind(x=r)': 'valid', 'kind(1.0)': 'valid', 'kind(box)': 'invalid intrinsic_type',
            "kind(z'ff')": 'invalid data_object',
            'kind(d)': 'invalid intrinsic_type', 'kind(missing)': 'unknown intrinsic_type',
            'kind(x=1,x=2)': 'invalid association', 'kind(a=1)': 'invalid association',
            'rank(a=box)': 'valid', 'rank(d)': 'valid', 'rank(c)': 'valid', 'rank(proc)': 'invalid data_object',
            'rank(missing)': 'unknown data_object', 'rank(x=1)': 'invalid association',
            'shape(1)': 'valid', 'shape(c)': 'valid', 'shape(d)': 'valid', 'shape(b)': 'invalid source_assumed_size',
            'shape(kind=ik,source=r)': 'valid', 'shape(r,kind=kind(1))': 'valid',
            'shape(a)': 'unknown source_availability', 'shape(r,kind=i)': 'invalid kind_constant',
            'shape(r,[1])': 'invalid kind_integer_scalar', 'shape(kind=4)': 'invalid association',
            'shape(missing)': 'unknown source_unknown',
        }
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'inquiry.f90')
            path.write_text('''subroutine inspect(x,other,proc,b,c,d)
use unavailable, only: missing, undecided
intrinsic kind, rank, shape
integer, parameter :: ik=4
integer :: i, other
optional other
procedure(), optional :: proc
real, optional :: x(:)
real :: b(2,*), c(..)
type(*) :: d(..)
type(real(8)) :: r(2)
real, allocatable :: a(:), s
real(8), pointer :: p, pv(:)
real(8), target :: y, v(2)
real(08) :: z
target z
integer, target :: n
real(4), target :: w
type container
  real, allocatable :: values(:)
end type
type(container) :: box
''' + ''.join(f'print *, {call}\n' for call in cases) + '''end
program shadow
integer :: kind(2), rank(2), shape(2)
print *, kind(1), rank(1), shape(1)
end
''')
            for source in (path, path.parent):
                cmd = [os.environ['FLINT_NATIVE'], 'tag', '--types', '--json', source]
                trees = [e['tree'] for row in map(json.loads, subprocess.check_output(cmd).splitlines())
                         if row['kind'] == 'print' for e in row['expressions']]
                roots = [t['nodes'][t['root']-1] for t in trees]
                self.assertEqual(len(roots), len(cases)+3)
                for node in roots[-3:]:
                    self.assertNotIn('argument_status', node)
                for (call, expected), node in zip(cases.items(), roots):
                    self.assertEqual(node['binding'], 'intrinsic', call)
                    self.assertEqual([node.get('argument_status'), node.get('argument_reason', '')],
                                     [expected.partition(' ')[0], expected.partition(' ')[2]], call)
                    category = 'integer' if call.startswith(('kind', 'rank', 'shape')) else 'logical'
                    result = {'category': category, 'rank': int(call.startswith('shape')), 'kind': 'default'}
                    if expected.endswith(' association'):
                        result = {'category': 'unknown'}
                    elif call.startswith('shape(') and ',' in call:
                        if 'kind=ik' in call or 'kind=i)' in call:
                            result['kind'] = 'ik' if 'kind=ik' in call else 'i'
                        else:
                            del result['kind']
                    self.assertEqual(node['type'], result, call)

    def test_inquiry_results(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'inquiries.f90')
            path.write_text('''subroutine inspect(x)
real, optional :: x
real, pointer :: p => null()
real, target :: y
real, allocatable :: a(:), s
logical :: ok
intrinsic :: associated
ok = PrEsEnT(a=x)
ok = allocated(array=a)
ok = allocated(scalar=s)
ok = associated(target=y,pointer=p)
ok = associated(p,target=y)
ok = .not. present(x) .or. associated(p)
associate (ready => allocated(a))
  ok = ready
end associate
ok = present()
ok = allocated(a,s)
ok = associated(target=y)
ok = associated(p,pointer=p)
ok = associated(pointer=p,y)
ok = present(wrong=x)
ok = allocated(:)
ok = object%present(x)
end subroutine
subroutine present()
end subroutine
''')
            for source in (path, path.parent):
                cmd = [os.environ['FLINT_NATIVE'], 'tag', '--types', '--json', source]
                trees = [e['tree'] for line in subprocess.check_output(cmd).splitlines()
                         for e in json.loads(line)['expressions'] if e['role'] == 'rhs']
                roots = [t['nodes'][t['root']-1] for t in trees]
                logical = {'category': 'logical', 'kind': 'default', 'rank': 0}
                self.assertEqual([r['type'] for r in roots], [logical]*7 + [{'category': 'unknown'}]*8)
                self.assertEqual([r['binding'] for r in roots[:5]], ['intrinsic']*5)

    def test_intrinsic_binding_and_result_are_independent(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'results.f90')
            path.write_text('''program demo
real, pointer :: p => null()
associate (v => abs([-1,2]))
  print *, v(1), min(unknown_fn(),2), int(z'ff')
end associate
end program
''')
            for source in (path, path.parent):
                cmd = [os.environ['FLINT_NATIVE'], 'tag', '--types', '--json', source]
                calls = {}
                for line in subprocess.check_output(cmd).splitlines():
                    for expr in json.loads(line)['expressions']:
                        tree = expr['tree']
                        for node in tree['nodes']:
                            if node['kind'] == 'reference':
                                name = expr['tokens'][node['first']-expr['first']]
                                calls[name] = (node['binding'], node['type']['category'])
                self.assertEqual(calls, {
                    'null': ('intrinsic', 'unknown'), 'abs': ('intrinsic', 'integer'),
                    'v': ('data', 'integer'), 'min': ('intrinsic', 'unknown'),
                    'unknown_fn': ('unresolved', 'unknown'), 'int': ('intrinsic', 'integer')})

    def test_intrinsic_wildcard_providers(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            caller = root / 'caller.f90'
            caller.write_text('''program demo
use api
intrinsic abs
print *, size([3]), size([4]), abs(-1)
end program
''')
            (root / 'api.f90').write_text('module api\nuse provider\nend module\n')
            def tags(source):
                return subprocess.check_output([os.environ['FLINT_NATIVE'], 'tag', '--types',
                                                '--compact', source], text=True)
            for source in (caller, root):
                text = tags(source)
                self.assertNotIn('reference[intrinsic] : integer(size', text)
                self.assertIn('reference[intrinsic] : integer(abs', text)
            provider = root / 'provider.f90'
            provider.write_text('module provider\nend module\n')
            self.assertEqual(tags(root).count('reference[intrinsic] : integer(size'), 2)
            provider.write_text('''module provider
contains
logical function size(i)
integer :: i(:)
size = i(1)>0
end function
end module
''')
            self.assertNotIn('reference[intrinsic] : integer(size', tags(root))
            caller.write_text('program demo\nuse provider, test => size\nprint *, size([3])\nend program\n')
            for source in (caller, root):
                self.assertIn('reference[intrinsic] : integer(size', tags(source))
            for use, implicit in [('use iso_c_binding', True), ('use, non_intrinsic :: iso_c_binding', False)]:
                caller.write_text(f'program demo\n{use}\nprint *, size([3])\nend program\n')
                for source in (caller, root):
                    self.assertEqual('reference[intrinsic] : integer(size' in tags(source), implicit)

    def test_intrinsic_module_parameters(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            client = root / 'client.f90'

            def outputs(source, role='output'):
                cmd = [os.environ['FLINT_NATIVE'], 'tag', '--types', '--json', source]
                rows = map(json.loads, subprocess.check_output(cmd).splitlines())
                result = []
                for row in rows:
                    if row['path'] != str(client):
                        continue
                    for expr in row['expressions']:
                        if expr['role'] == role:
                            tree = expr['tree']
                            result.append(tree['nodes'][tree['root'] - 1]['type'])
                return result

            scalar = dict(category='integer', kind='default', rank=0)
            vector = dict(scalar, rank=1)
            real = dict(scalar, category='real')
            unknown = dict(category='unknown')
            client.write_text('''program test
use, intrinsic :: iso_fortran_env, out => output_unit
use iso_c_binding, only: ck => C_DOUBLE, c_char, c_null_char
print *, out, output_unit, int64, integer_kinds, integer_kinds(1), ck, c_char, c_int
print *, stat_unlocked_failed_image, c_null_char
block
real :: int64
print *, int64, out
end block
end program
''')
            for source in (client, root):
                self.assertEqual(outputs(source), [scalar, unknown, scalar, vector, scalar, scalar,
                                                   scalar, unknown, scalar, dict(category='character', rank=0),
                                                   real, scalar])
            client.write_text('''module headers
use iso_c_binding, only: c_int
interface
integer(c_int) function visible()
import c_int
end function
integer(c_int) function hidden()
end function
integer(word) function direct()
use iso_fortran_env, only: word => int64
end function
end interface
end module
''')
            for source in (client, root):
                self.assertEqual(outputs(source, 'kind'), [scalar, unknown, scalar])
            client.write_text('''program test
use, non_intrinsic :: iso_fortran_env, only: int64
use, intrinsic :: iso_fortran_env, only: alias => int64
use iso_fortran_env, only: plain => int64
print *, int64, alias, plain
end program
''')
            for source in (client, root):
                self.assertEqual(outputs(source), [unknown, scalar, scalar])
            provider = root / 'provider.f90'
            provider.write_text('module iso_fortran_env\nreal :: int64\nend module\n')
            self.assertEqual(outputs(root), [real, scalar, real])
            provider.write_text('''module api
use, intrinsic :: iso_fortran_env, only: word => int64, hidden => int32
private
public :: word
end module
''')
            client.write_text('''program test
use api, only: word, hidden
use iso_fortran_env, only: word => int64, x => int32
use iso_c_binding, only: x => c_int
print *, word, hidden, x
end program
''')
            self.assertEqual(outputs(root), [scalar, unknown, unknown])
            self.assertEqual(outputs(client), [unknown, unknown, unknown])
            client.write_text('''program test
use iso_fortran_env, only: unit => output_unit
print *, unit
end program
''')
            for source in (client, root):
                cmd = [os.environ['FLINT_NATIVE'], 'tag', '--access', '--json', source]
                rows = map(json.loads, subprocess.check_output(cmd).splitlines())
                node = next(row['expressions'][0]['tree']['nodes'][0] for row in rows if row['kind'] == 'print')
                self.assertEqual(node['module_parameter'], 'iso_fortran_env::output_unit')
                self.assertNotIn('declaration_token', node)
                self.assertNotIn('project_object', node)

    def test_intrinsic_scope_barriers(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'scope.f90')
            path.write_text('''subroutine ranked(x)
real :: x(..)
select rank (size => x)
rank(1)
  print *, size(1)
end select
print *, size([1])
end subroutine
subroutine typed(x)
class(*) :: x(:)
select type (abs => x)
type is (real)
  print *, abs(1)
end select
print *, abs(-1)
end subroutine
subroutine old
integer :: i
common /store/ int(10)
size(i) = 1.0 / i
print *, int(1), size(2)
end subroutine
''')
            for source in (path, path.parent):
                out = subprocess.check_output([os.environ['FLINT_NATIVE'], 'tag', '--types',
                                               '--compact', source], text=True)
                self.assertEqual(out.count('reference[intrinsic]'), 2, out)
                self.assertIn('reference[intrinsic] : integer(size', out)
                self.assertIn('reference[intrinsic] : integer(abs', out)

    def test_local_kind_origins(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'kinds.f90')
            path.write_text('''program demo
integer, parameter :: wp=8
real(wp) :: x
block
  integer, parameter :: wp=4
  real(wp) :: y
  print *, real(1,wp)+x, x+1.0_wp, y+1.0_wp
  print *, real(1,wp)+y, int(z'ff'), real(z'3f800000')
end block
print *, x+1.0_wp
end program
''')
            for source in (path, path.parent):
                out = subprocess.check_output([os.environ['FLINT_NATIVE'], 'tag', '--types',
                                               '--compact', source], text=True)
                self.assertEqual(out.count('add : real(?)'), 2, out)
                self.assertEqual(out.count('add : real(wp)'), 3, out)
                self.assertNotIn('rank=?', out)
                self.assertIn('reference[intrinsic] : real(real', out)

    def test_inquiry_shadowing(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'client.f90')
            path.write_text('''module client
contains
subroutine check(x)
use missing, only: allocated
integer :: x
external :: associated
print *, present(x), allocated(x), associated(x)
end subroutine
integer function present(x)
integer :: x
present = x
end function
subroutine arrays()
real :: associated(2)
print *, associated(1)
associate (allocated => missing_name)
  print *, allocated(1)
end associate
end subroutine
end module
subroutine renamed()
use fields, only: present => values
print *, present(1)
end subroutine
''')
            (path.parent / 'fields.f90').write_text('''module fields
integer :: values(2)
end module
''')
            for source in (path, path.parent):
                cmd = [os.environ['FLINT_NATIVE'], 'tag', '--types', '--compact', source]
                text = subprocess.check_output(cmd, text=True)
                self.assertNotIn('[intrinsic]', text)
                self.assertIn('reference[data] : real', text)
                if source == path.parent:
                    self.assertIn('reference[data] : integer', text)

    def test_intrinsic_designators(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'parts.f90')
            path.write_text("""program p
type box
    logical :: re, kind
end type
type(box) :: b
complex(8) :: z(3)
character(4) :: words(3)
print *, z%RE, z(1)%im, z%kind, words%len, b%re, b%kind, missing%im
z(2)%im = z(1)%re
end
""")
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--json', path]
            def rows(mode):
                return list(map(json.loads, subprocess.check_output([*cmd, mode]).splitlines()))
            trees = [e['tree'] for e in rows('--access')[7]['expressions']]
            roots = [t['nodes'][t['root']-1] for t in trees]
            self.assertEqual([(n['type']['category'], n['type'].get('rank')) for n in roots[:6]],
                             [('real',1), ('real',0), ('integer',0), ('integer',0), ('logical',0), ('logical',0)])
            self.assertEqual(roots[0]['type']['kind'], '8')
            self.assertEqual([t['nodes'][r['children'][-1]-1].get('rule') for t,r in zip(trees,roots)],
                             [915,915,916,916,None,None,None])
            self.assertEqual([(a['name'],a['access']) for a in rows('--dependencies')[8]['accesses']],
                             [('z','write'), ('z','read')])

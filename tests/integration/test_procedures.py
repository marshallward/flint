import json
import os
import subprocess
import tempfile
from pathlib import Path
import unittest


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
class ProceduresTests(unittest.TestCase):
    def test_sequence_association(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'sequence.f90')
            path.write_text('''subroutine caller(x,p,n)
integer :: a(0:1,3:5), x(:), n, b(n)
integer, pointer :: p(:)
call take(a)
call take(a(0,4))
call take(a(1,4))
call take([1,2])
call take([1,2,3,4])
call take(1)
call take(b)
call take((a(0,4)))
call take(a(n,4))
call rest(a(n,4))
call rest(p(1))
call rest(x(1))
call rest(x)
call rest(a(:,4))
call output(a(1,4))
call output(a([0,1],4))
call sized(count=4,z=a(0,4))
call sized(a,7)
call sized(a,n)
call sized([integer::],-1)
contains
subroutine sized(z,count)
integer :: count, z(count)
end subroutine
subroutine take(z)
integer :: z(4)
end subroutine
subroutine rest(z)
integer :: z(*)
end subroutine
subroutine output(z)
integer, intent(out) :: z(*)
end subroutine
end subroutine
''')
            for src in (path, tmp):
                out = subprocess.check_output([os.environ['FLINT_NATIVE'], 'tag', '--types', '--json', src])
                calls = [r for r in map(json.loads, out.splitlines()) if r['kind'] == 'call']
                self.assertEqual([r.get('argument_reason', r.get('argument_status')) for r in calls], [
                    'valid', 'valid', 'sequence_short', 'sequence_short', 'valid', 'rank_mismatch',
                    'sequence_association', 'rank_mismatch', 'sequence_association', 'valid',
                    'rank_mismatch', 'rank_mismatch', 'valid', 'valid', 'valid', 'definable_required',
                    'valid', 'sequence_short', 'sequence_association', 'valid',
                ])

    def test_component_and_unlimited_dummies(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'components.f90')
            path.write_text('''program demo
type :: box
 integer :: n, v(4)
end type
type(box) :: b
call set(b%n)
call set(b%v(1))
call any_scalar(2)
call any_scalar(b)
call any_scalar(b%v)
call data(1.)
call data(b%v)
contains
subroutine set(z)
integer, intent(out) :: z
end subroutine
subroutine any_scalar(z)
class(*), intent(in) :: z
end subroutine
subroutine data(z)
type(*), intent(in) :: z(..)
end subroutine
end program
''')
            for src in (path, tmp):
                out = subprocess.check_output([os.environ['FLINT_NATIVE'], 'tag', '--types', '--json', src])
                calls = [r for r in map(json.loads, out.splitlines()) if r['kind'] == 'call']
                self.assertEqual([r.get('argument_reason', r.get('argument_status')) for r in calls],
                                 ['valid', 'valid', 'valid', 'valid', 'rank_mismatch', 'valid', 'valid'])

    def test_type_guard_calls(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'guards.f90')
            path.write_text('''module guards
type :: parent
 integer :: n
end type
type, extends(parent) :: child
end type
interface child
 module procedure construct
end interface
contains
type(child) function construct()
end function
subroutine take(x)
type(child) :: x
end subroutine
subroutine number(x)
integer :: x
end subroutine
subroutine run(x,y)
class(parent) :: x
class(*) :: y
select type(x)
type is(child)
 call take(x)
 select type(t=>y)
 type is(integer)
   call number(t)
   call take(x)
 class default
   call number(t)
 end select
end select
call take(x)
end subroutine
end module
''')
            for src in (path, tmp):
                out = subprocess.check_output([os.environ['FLINT_NATIVE'], 'tag', '--types', '--json', src])
                calls = [r for r in map(json.loads, out.splitlines()) if r['kind'] == 'call']
                self.assertEqual([r.get('argument_status') for r in calls],
                                 ['valid', 'valid', 'valid', 'unknown', 'invalid'])

    def test_derived_dummy_identity(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'objects.f90')
            path.write_text('''module objects
type :: box
 integer :: n
end type
type :: item
 real :: y
end type
interface choose
module procedure fa,fb
end interface
contains
integer function fa(x)
type(box) :: x
end function
real function fb(x)
type(item) :: x
end function
subroutine test
type(box) :: x
type(item) :: y
print *, choose(x),choose(y),fa(x),fa(y)
end subroutine
end module
''')
            Path(tmp, 'client.f90').write_text('''program demo
use objects, only: renamed=>box,item,choose,fa
type(renamed) :: x
type(item) :: y
print *, choose(x),choose(y),fa(x),fa(y)
end
''')
            for src in (path, tmp):
                out = subprocess.check_output([os.environ['FLINT_NATIVE'], 'tag', '--types', '--json', src])
                rows = [r for r in map(json.loads, out.splitlines()) if r['kind'] == 'print']
                self.assertEqual(len(rows), 1 if src == path else 2)
                for row in rows:
                    nodes = [t['nodes'][t['root']-1] for t in (e['tree'] for e in row['expressions'])]
                    self.assertEqual([n['type']['category'] for n in nodes], ['integer', 'real', 'integer', 'integer'])
                    self.assertEqual([n.get('argument_status') for n in nodes], ['valid', 'valid', 'valid', 'invalid'])

    def test_linked_dummy_kinds(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / 'provider.f90').write_text('''module kinds
integer, parameter :: wp=8, other=8
end module
module provider
use kinds, only: precision=>wp
interface choose
  module procedure use_real, use_int
end interface
contains
integer function use_real(x)
real(precision) :: x
end function
real function use_int(x)
integer :: x
end function
subroutine take(x)
real(precision) :: x
end subroutine
end module
module relay
use kinds, only: rk=>wp
end module
''')
            (root / 'child.f90').write_text('''submodule(provider) child
contains
subroutine run
real(precision) :: z
call take(z)
call take(1._precision)
end subroutine
end submodule
''')
            (root / 'client.f90').write_text('''program client
use relay, only: local=>rk
use kinds, only: precision=>other
use provider, only: take, choose, use_real
real(local) :: x
real(precision) :: y
call take(x)
call take(1._local)
call take(y)
call take(1.0_8)
print *,choose(x),choose(y),use_real(x),use_real(y)
block
  integer, parameter :: local=4
  call take(1._local)
end block
end program
''')
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--types', '--json', root]
            default = list(map(json.loads, subprocess.check_output(cmd).splitlines()))
            self.assertEqual([r.get('argument_status') for r in default
                              if r['kind'] == 'call' and Path(r['path']).name == 'client.f90'],
                             ['valid']*4 + ['invalid'])
            rows = list(map(json.loads, subprocess.check_output(cmd + ['--processor=standard']).splitlines()))
            calls = [r for r in rows if r['kind'] == 'call' and Path(r['path']).name == 'client.f90']
            child = [r for r in rows if r['kind'] == 'call' and Path(r['path']).name == 'child.f90']
            self.assertEqual([r.get('argument_status') for r in child], ['valid', 'valid'])
            self.assertEqual([r.get('argument_status') for r in calls],
                             ['valid', 'valid', 'unknown', 'unknown', 'unknown'])
            self.assertEqual([r['argument_reason'] for r in calls[2:]], ['kind_unknown']*3)
            nodes = [t['nodes'][t['root']-1] for r in rows if r['kind'] == 'print'
                     for t in (e['tree'] for e in r['expressions'])]
            self.assertEqual([n.get('argument_status') for n in nodes], ['valid', None, 'valid', 'unknown'])
            self.assertEqual([n['type']['category'] for n in nodes], ['integer', 'unknown', 'integer', 'integer'])

    def test_explicit_interface_arguments(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / 'caller.f90'
            path.write_text('''subroutine caller(x,y)
integer, intent(in) :: x
integer :: y
intent(in) :: y
type box
  integer :: n
end type
type(box), target :: b
integer :: v(2), n
interface
  elemental subroutine copy(a,z)
    integer, intent(in) :: a
    integer, intent(out) :: z
  end subroutine
  subroutine read_ptr(p)
    integer, pointer, intent(in) :: p
  end subroutine
  subroutine wide(i)
    integer(8) :: i
  end subroutine
  subroutine any_rank(i)
    integer :: i
    dimension :: i(..)
  end subroutine
end interface
call copy(x,v)
call copy(v,n)
call copy(x,x)
call read_ptr(b%n)
call read_ptr(n)
call wide(1_4)
call wide(1_8)
call copy(x,y)
call any_rank(v)
call wide(missing)
end
''')
            for src in (path, tmp):
                out = subprocess.check_output([os.environ['FLINT_NATIVE'], 'tag', '--types', '--json', src])
                calls = [r for r in map(json.loads, out.splitlines()) if r['kind'] == 'call']
                self.assertEqual([r.get('argument_status') for r in calls],
                                 ['valid', 'invalid', 'invalid', 'unknown', 'invalid', 'invalid', 'valid',
                                  'invalid', 'valid', 'unknown'])
                self.assertEqual(calls[-1]['argument_reason'], 'actual_unknown')
                self.assertEqual([r['argument_reason'] for r in calls if r['argument_status'] == 'invalid'],
                                 ['rank_mismatch', 'definable_required', 'pointer_required', 'kind_mismatch',
                                  'definable_required'])

    def test_procedure_arguments(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            provider = root / 'provider.f90'
            provider.write_text('''module provider
interface choose
  module procedure scalar, vector
end interface
interface put
  module procedure put_real, put_integer
end interface
contains
integer function scalar(x)
real :: x
end function
real function vector(x)
real :: x(:)
end function
real function mix(x,bias,last_required_argument)
real :: x,last_required_argument
integer :: bias
optional :: bias
end function
integer function many(a,b,c,d,e,f,g,h,i,j)
integer :: a,b,c,d,e,f,g,h,i,j
end function
elemental real function combine(x,y)
real,intent(in)::x,y
end function
subroutine put_real(x)
real, intent(out) :: x
end subroutine
subroutine put_integer(x)
integer, intent(in) :: x
end subroutine
subroutine take(a,b)
real, allocatable :: a(:)
integer, optional :: b
end subroutine
subroutine empty()
end subroutine
subroutine local
''' + self.procedure_body() + 'end subroutine\nend module\n')
            (root / 'relay.f90').write_text('''module relay
use provider, only: pick=>choose, mix, many, combine, put, take, empty
end module
''')
            client = root / 'client.f90'
            client.write_text('program client\nuse relay\n' + self.procedure_body().replace('choose(', 'pick(') + 'end\n')
            for src, file in [(provider, provider), (root, provider), (root, client)]:
                cmd = [os.environ['FLINT_NATIVE'], 'tag', '--types', '--json', src]
                rows = [r for r in map(json.loads, subprocess.check_output(cmd).splitlines())
                        if Path(r['path']) == file]
                nodes = [t['nodes'][t['root']-1] for r in rows if r['kind'] == 'print'
                         for t in (e['tree'] for e in r['expressions'])]
                def status(node):
                    return node.get('argument_reason', node.get('argument_status'))
                self.assertEqual([status(n) for n in nodes], [
                    'valid', 'valid', 'association', 'association', 'association', 'association',
                    'type_mismatch', 'rank_mismatch', 'valid', 'association',
                    'valid', 'shape_mismatch', 'valid', 'valid', None, None,
                ], (src, file))
                self.assertEqual(nodes[6]['type']['category'], 'real')
                self.assertEqual(nodes[10]['type']['rank'], 1)
                self.assertEqual([n['type']['category'] for n in nodes[-4:]], ['integer', 'real', 'unknown', 'unknown'])
                calls = [r for r in rows if r['kind'] == 'call' or r.get('action') == 'call']
                self.assertEqual([status(r) for r in calls], [
                    'valid', 'definable_required', 'valid', 'valid', 'allocatable_required',
                    'association', 'valid', 'association', None, 'valid',
                ])
                self.assertFalse(any(e['role']=='callee' for r in calls for e in r['expressions']))
                access = subprocess.check_output([os.environ['FLINT_NATIVE'], 'tag', '--access', '--json', src])
                targets = [e['tree']['nodes'][0] for r in map(json.loads, access.splitlines())
                           if Path(r['path']) == file for e in r['expressions'] if e['role']=='callee']
                self.assertEqual([status(n) for n in targets], [status(r) for r in calls])
                self.assertIn('subroutine_token' if src == provider else 'project_subroutine', targets[1])

    @staticmethod
    def procedure_body():
        return '''real :: x,a(2),b(3)
real,allocatable :: v(:)
print *,mix(1.,LAST_REQUIRED_ARGUMENT=2.),mix(1.,3,2.),mix(1.),mix(1.,x=1.),mix(x=1.,2.),mix(bad=1.)
print *,mix(1,3,2.),mix(a,3,2.),many(1,2,3,4,5,6,7,8,j=10,i=9),many(1,2,3,4,5,6,7,8,9)
print *,combine(a,x),combine(a,b),choose(x),choose(a),choose(missing),choose(1)
call put(x)
call put(2.)
call put(1)
call take(v)
call take(a)
call take(v,a=v)
call empty
call empty(1)
call missing(2)
if (.true.) call put(x)
'''

    def test_declared_function_results(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            provider = root / 'functions.f90'
            provider.write_text('''module functions
implicit none
integer, parameter :: wp=8
type :: point
  integer :: x
end type
interface generic
  module procedure scale
end interface
private :: hidden
contains
pure real(wp) elemental function scale(a) result(value)
real(wp), intent(in) :: a
value = a
end function
function matrix(n) result(out)
integer :: n
real(wp), dimension(n,n) :: out
end function
function flags()
logical :: flags(2)
flags = .true.
end function
type(point) function origin()
origin%x = 0
end function
integer function step(result)
integer :: result
step = result
step = step+1
end function
character(len=4) function hidden()
hidden = "demo"
end function
subroutine run()
real(wp) :: values(3)
print *, scale(values), matrix(2), flags(), origin(), step(3), hidden()
end subroutine
end module
''')
            (root / 'relay.f90').write_text('''module relay
use functions, only: renamed => scale, matrix, flags, origin, step, generic
end module
''')
            client = root / 'client.f90'
            client.write_text('''program demo
use relay
implicit none
real(8) :: values(3)
print *, renamed(values), matrix(2), flags(), origin(), step(3)
print *, renamed(a=1.0_8), generic(values)
associate (pt => origin())
  print *, pt%x
end associate
block
  integer :: matrix(2)
  print *, matrix(1)
end block
end program
''')
            def results(source, file, role='output'):
                cmd = [os.environ['FLINT_NATIVE'], 'tag', '--types', '--json', source]
                rows = []
                for record in map(json.loads, subprocess.check_output(cmd).splitlines()):
                    if Path(record['path']) != file:
                        continue
                    for e in record['expressions']:
                        if e['role'] != role:
                            continue
                        tree = e['tree']
                        node = tree['nodes'][tree['root']-1]
                        t = node['type']
                        rows.append((node.get('binding'), t['category'], t.get('kind', t.get('name')), t.get('rank')))
                return rows
            expected = [('procedure', 'real', 'wp', 1), ('procedure', 'real', 'wp', 2),
                        ('procedure', 'logical', 'default', 1), ('procedure', 'derived', 'point', 0),
                        ('procedure', 'integer', 'default', 0)]
            for source in (provider, root):
                self.assertEqual(results(source, provider), expected + [('procedure', 'character', 'default', 0)])
                self.assertIn((None, 'integer', 'default', 0), results(source, provider, 'rhs'))
            self.assertEqual(results(root, client), expected + [
                ('procedure', 'real', 'wp', 0), ('procedure', 'real', 'wp', 1),
                (None, 'integer', 'default', 0), ('data', 'integer', 'default', 0)])
            self.assertEqual(results(client, client)[0], ('unresolved', 'unknown', None, None))

    def test_function_identity_boundaries(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            path = root / 'client.f90'
            path.write_text('''program demo
interface choose
  procedure choose, other
end interface
print *, choose(2), vector(), missing(1), untyped()
contains
integer function choose(i)
integer :: i
choose = i
end function
real function other(x)
real :: x
other = x
end function
real function vector() result(r)
dimension r(2)
r = 1.
end function
function untyped()
untyped = 2.
end function
end program
''')
            (root / 'unrelated.f90').write_text('integer function missing(i)\nmissing=i\nend function\n')
            for source in (path, root):
                cmd = [os.environ['FLINT_NATIVE'], 'tag', '--types', '--compact', source]
                out = subprocess.check_output(cmd, text=True)
                self.assertIn('reference[procedure] : integer(choose : unknown', out)
                self.assertIn('reference[procedure] : real rank=1(vector', out)
                self.assertIn('reference : unknown(missing', out)
                self.assertIn('reference[procedure] : unknown(untyped', out)

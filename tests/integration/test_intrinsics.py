import json
import os
import subprocess
import tempfile
from pathlib import Path
import unittest


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
class IntrinsicsTests(unittest.TestCase):
    def test_argument_dependent_intrinsics(self):
        cases = [
            ('trim(string=s)', 'character', 'ck', 0),
            ('trim(s)//trim(s)', 'character', 'ck', 0),
            ('size(a)', 'integer', 'default', 0),
            ('size(a,2)', 'integer', 'default', 0),
            ('size(kind=ik,array=a)', 'integer', 'ik', 0),
            ('size(a,dim=1,kind=8)', 'integer', '8', 0),
            ('size(a,1,ik)', 'integer', 'ik', 0),
            ('size(a,kind=kind(1))', 'integer', None, 0),
            ('min(a,0.0_wp)', 'real', 'wp', 2),
            ('MAX(0.0_wp,a(:,1),a(:,2))', 'real', 'wp', 1),
            ('min(a2=s,a1=trim(s))', 'character', 'ck', 0),
            ('max(1,a5=3,a2=size(a))', 'integer', 'default', 0),
            ('min(1_ik,2_jk)', 'integer', 'ik', 0),
            ('abs(a=-3_ik)', 'integer', 'ik', 0),
            ('abs(z)', 'real', 'wp', 1),
            ('abs((3.,4.))', 'real', 'default', 0),
            ('abs((1,2.0_wp))', 'real', 'wp', 0),
            ('sqrt(x=z)', 'complex', 'wp', 1),
            ('sqrt(abs(a))', 'real', 'wp', 2),
            ('sqrt(4.d0)', 'real', 'double', 0),
            ('real(z)', 'real', 'wp', 1),
            ('real(a)', 'real', 'default', 2),
            ('real(kind=4,a=z)', 'real', '4', 1),
            ('real(missing)', 'real', None, None),
            ('int(a(:,1))', 'integer', 'default', 1),
            ('int(z,ik)', 'integer', 'ik', 1),
            ('int(a,kind=kind(1))', 'integer', None, 2),
            ('any(mask=m)', 'logical', 'lk', 0),
            ('any(dim=1,mask=m)', 'logical', 'lk', 1),
            ('any(m(:,1),1)', 'logical', 'lk', 0),
            ('any(abs(a)>1.0_wp,dim=2)', 'logical', 'default', 1),
            ('any(unknown_mask,1)', 'logical', None, None),
        ]
        invalid = ['size(a,a,dim=1)', 'size(kind=8)', 'trim(a)', 'max(1)', 'min(1,2.)',
                   'max(a,a(:,1))', 'min(1,a1=2)', 'max(a2=1,a2=2)', 'min(a2=1,2)',
                   'max(a3=1,a1=2)', 'max(1,2,a3=3,a3=4)', 'max(.true.,.false.)',
                   'abs(s)', 'sqrt(1)', 'sqrt(a=a)', 'real(m)', 'int(kind=ik)',
                   'any(.true.)', 'any(a)', 'any(m,1,dim=2)']
        cases.extend((expr, 'unknown', None, None) for expr in invalid)
        # Exercise indexed keyword lookup and a sparse suffix without
        # allocating storage proportional to the suffix.
        many = ','.join(f'a{i}={i}' for i in range(20, 0, -1))
        cases.extend([(f'max({many},a9999999999=0)', 'integer', 'default', 0),
                      (f'min({many},A19=0)', 'unknown', None, None)])
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'intrinsics.f90')
            path.write_text('''program test
integer, parameter :: wp=8, ik=8, jk=ik, ck=1, lk=1
real(wp) :: a(3,2)
complex(wp) :: z(3)
logical(lk) :: m(3,2)
character(len=8,kind=ck) :: s
''' + ''.join(f'x = {expr}\n' for expr, *_ in cases) + 'end program\n')
            for source in (path, path.parent):
                cmd = [os.environ['FLINT_NATIVE'], 'tag', '--types', '--json', source]
                trees = [e['tree'] for line in subprocess.check_output(cmd).splitlines()
                         for e in json.loads(line)['expressions'] if e['role'] == 'rhs']
                self.assertEqual(len(trees), len(cases))
                for tree, (expr, category, kind, rank) in zip(trees, cases):
                    root = tree['nodes'][tree['root']-1]
                    value = root['type']
                    self.assertEqual((value['category'], value.get('kind'), value.get('rank')),
                                     (category, kind, rank), expr)
                    if root['kind'] == 'reference' and category != 'unknown':
                        self.assertEqual(root['binding'], 'intrinsic', expr)

    def test_unary_math(self):
        self.check_elementals([
            ('abs(z)', 'valid', 'real', 'wp', 1),
            ('abs(m)', 'invalid', 'unknown', None, None),
            ('aimag(z=z)', 'valid', 'real', 'wp', 1),
            ('conjg(z)', 'valid', 'complex', 'wp', 1),
            ('conjg(x)', 'invalid', 'unknown', None, None),
            ('sin(x=z)', 'valid', 'complex', 'wp', 1),
            ('asind(z)', 'invalid', 'unknown', None, None),
            ('sqrt(-1.0)', 'invalid', 'real', 'default', 0),
            ('sqrt(-0.0_wp)', 'valid', 'real', 'wp', 0),
            ('sqrt(x)', 'unknown', 'real', 'wp', 1),
            ('log(z)', 'unknown', 'complex', 'wp', 1),
            ('log10(0.0e10)', 'invalid', 'real', 'default', 0),
            ('acospi(-1.)', 'valid', 'real', 'default', 0),
            ('asin(1.25)', 'invalid', 'real', 'default', 0),
            ('gamma(-2.)', 'invalid', 'real', 'default', 0),
            ('cos(a=x)', 'invalid', 'unknown', None, None),
            ('exp(sin(x))', 'valid', 'real', 'wp', 1),
        ])

    def test_binary_math(self):
        self.check_elementals([
            ('atan(x=z)', 'valid', 'complex', 'wp', 1),
            ('atan(y=x)', 'invalid', 'unknown', None, None),
            ('atan(x=0.,y=0.)', 'invalid', 'real', 'default', 0),
            ('atan(x,1._wp)', 'valid', 'real', 'wp', 1),
            ('atanpi(x)', 'valid', 'real', 'wp', 1),
            ('atan2d(x,x)', 'unknown', 'real', 'wp', 1),
            ('atan2(0.,x=1.)', 'valid', 'real', 'default', 0),
            ('atan2(1.)', 'invalid', 'unknown', None, None),
            ('mod(3,0)', 'invalid', 'integer', 'default', 0),
            ('modulo(a=3,p=i)', 'unknown', 'integer', 'default', 0),
            ('mod([1,2],2)', 'valid', 'integer', 'default', 1),
            ('dim(1,2.)', 'invalid', 'integer', 'default', 0),
            ('sign(1_4,2_8)', 'valid', 'integer', '4', 0),
            ('hypot(x,y)', 'invalid', 'real', 'wp', 1),
            ('hypot(1._4,2._8)', 'invalid', 'real', '4', 0),
            ('hypot(1._wp,2._ik)', 'unknown', 'real', 'wp', 0),
            ('dprod(1.d0,2.)', 'invalid', 'real', 'double', 0),
            ('nearest(x,-0.)', 'invalid', 'real', 'wp', 1),
            ('scale(1._wp,[1,2])', 'valid', 'real', 'wp', 1),
            ('set_exponent(x,2.)', 'invalid', 'real', 'wp', 1),
        ])

    def test_rounding(self):
        self.check_elementals([
            ('aint(x)', 'valid', 'real', 'wp', 1),
            ('anint(kind=ik,a=x)', 'valid', 'real', 'ik', 1),
            ('floor(x)', 'valid', 'integer', 'default', 1),
            ('ceiling(a=x,kind=8)', 'valid', 'integer', '8', 1),
            ('nint(x,i)', 'invalid', 'integer', 'i', 1),
            ('nint(z)', 'invalid', 'integer', 'default', 1),
            ('exponent(x)', 'valid', 'integer', 'default', 1),
            ('exponent(x,kind=8)', 'invalid', 'unknown', None, None),
        ])

    def test_conversions(self):
        self.check_elementals([
            ("int(z'ff',ik)", 'valid', 'integer', 'ik', 0),
            ("real(b'101')", 'valid', 'real', 'default', 0),
            ("dble(o'17')", 'valid', 'real', 'double', 0),
            ('int(m)', 'invalid', 'unknown', None, None),
            ('real(z)', 'valid', 'real', 'wp', 1),
            ('real(x,kind=i)', 'invalid', 'real', 'i', 1),
            ('logical(l=m,kind=ik)', 'valid', 'logical', 'ik', 0),
            ('logical(i)', 'invalid', 'logical', 'default', 0),
            ('cmplx(z)', 'valid', 'complex', 'default', 1),
            ('cmplx(z,wp)', 'valid', 'complex', 'wp', 1),
            ('cmplx(z,y=1.)', 'invalid', 'complex', 'default', 1),
            ('cmplx(1,wp)', 'valid', 'complex', 'default', 0),
            ('cmplx(x,y,wp)', 'invalid', 'complex', 'wp', 1),
            ('cmplx(y=x,x=1,kind=wp)', 'valid', 'complex', 'wp', 1),
            ('cmplx(missing,wp)', 'unknown', 'complex', None, None),
            ("cmplx(z'1',z'2')", 'valid', 'complex', 'default', 0),
            ("floor(z'1')", 'invalid', 'integer', 'default', 0),
        ])

    def test_extrema(self):
        self.check_elementals([
            ('max(1._wp,x,2._wp)', 'valid', 'real', 'wp', 1),
            ('min(a2=x,a1=1._wp,a9=y)', 'invalid', 'real', 'wp', 1),
            ('min(1_4,2_8)', 'invalid', 'integer', None, 0),
            ('max(1_ik,2_wp)', 'unknown', 'integer', None, 0),
            ('max(missing,2,3.)', 'invalid', 'unknown', None, None),
            ("min('a','abc')", 'valid', 'character', 'default', 0),
            ('max(1,2,a40=.true.)', 'invalid', 'unknown', None, None),
            ('min(1,a1=2)', 'invalid', 'unknown', None, None),
        ])

    def check_elementals(self, cases):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'math.f90')
            path.write_text('''program math
integer, parameter :: wp=8, ik=4
real(wp) :: x(3), y(2)
complex(wp) :: z(3)
logical :: m
integer :: i
''' + ''.join(f'print *, {call}\n' for call, *_ in cases) + 'end\n')
            for source in (path, path.parent):
                cmd = [os.environ['FLINT_NATIVE'], 'tag', '--types', '--json', '--processor=standard', source]
                trees = [e['tree'] for row in map(json.loads, subprocess.check_output(cmd).splitlines())
                         if row['kind'] == 'print' for e in row['expressions']]
                self.assertEqual(len(trees), len(cases))
                for (call, status, category, kind, rank), tree in zip(cases, trees):
                    node = tree['nodes'][tree['root']-1]
                    self.assertEqual(node.get('binding'), 'intrinsic', call)
                    self.assertEqual(node.get('argument_status'), status, (call, node))
                    result = node['type']
                    self.assertEqual((result['category'], result.get('kind'), result.get('rank')),
                                     (category, kind, rank), call)

    def test_array_intrinsics(self):
        # Argument validity, category, kind and result rank are independent.
        cases = [
            ('lbound(b)', 'valid', 'integer', 'default', 1),
            ('lbound(b,2)', 'valid', 'integer', 'default', 0),
            ('ubound(b)', 'invalid assumed_size_dim', 'integer', 'default', 1),
            ('ubound(b,2)', 'invalid assumed_size_dim', 'integer', 'default', 0),
            ('ubound(kind=ik,array=b,dim=1)', 'valid', 'integer', 'ik', 0),
            ('lbound(c)', 'valid', 'integer', 'default', 1),
            ('ubound(c,1)', 'unknown dim_unknown', 'integer', 'default', 0),
            ('lbound(a,d)', 'invalid dim_optional', 'integer', 'default', 0),
            ('ubound(a,kind=i)', 'invalid kind_constant', 'integer', 'i', 1),
            ('ubound(a,kind=8)', 'valid', 'integer', '8', 1),
            ('lbound(1)', 'invalid array_required', 'integer', 'default', 1),
            ('all(m)', 'valid', 'logical', '1', 0),
            ('any(m,dim=3)', 'invalid dim_range', 'logical', '1', 1),
            ('all(mask=m,dim=d)', 'unknown dim_unknown', 'logical', '1', 1),
            ('any(m,dim=[1])', 'invalid dim_integer_scalar', 'logical', '1', 1),
            ('any(.true.)', 'invalid logical_array', 'unknown', None, None),
            ('count(m,d)', 'invalid dim_optional', 'integer', 'default', 1),
            ('count(m,2,ik)', 'valid', 'integer', 'ik', 1),
            ('count(mask=m,kind=kind(1))', 'valid', 'integer', None, 0),
            ('count(a)', 'invalid logical_array', 'integer', 'default', 0),
            ('count(m,kind=1.)', 'invalid kind_integer_scalar', 'integer', None, 0),
            ('sum(a)', 'valid', 'real', '8', 0),
            ('sum(a,m)', 'valid', 'real', '8', 0),
            ('sum(a,2,m)', 'valid', 'real', '8', 1),
            ('sum(a,dim=m)', 'invalid dim_integer_scalar', 'real', '8', 1),
            ('sum(a,mask=i)', 'invalid mask_logical', 'real', '8', 0),
            ('sum(a,unknown_arg)', 'unknown dim_or_mask', 'real', '8', None),
            ('sum(v,unknown_arg)', 'unknown dim_or_mask', 'real', '8', 0),
            ('sum(a,unknown_arg,mask=m)', 'unknown dim_unknown', 'real', '8', 1),
            ('sum(a,dim=i,mask=bad)', 'invalid mask_shape', 'real', '8', 1),
            ('sum(a,mask=m(:,1))', 'invalid mask_shape', 'real', '8', 0),
            ('sum(a,dim=1,dim=2)', 'invalid association', 'unknown', None, None),
            ('sum(a,mask=m,1)', 'invalid association', 'unknown', None, None),
            ('sum(z,mask=.true.)', 'valid', 'complex', '8', 0),
            ('sum(m)', 'invalid numeric_array', 'unknown', None, None),
            ('sum(b)', 'invalid reduction_shape', 'real', '8', 0),
            ('product(c)', 'invalid reduction_shape', 'real', '8', 0),
            ('product(dim=2,mask=m,array=a)', 'valid', 'real', '8', 1),
            ('product(x,x>0)', 'valid', 'real', '8', 0),
            ('product(x,y)', 'unknown mask_shape_unknown', 'real', '8', 0),
            ('product([2,3],[.true.,.false.])', 'valid', 'integer', 'default', 0),
            ('maxval(a,1,.false.)', 'valid', 'real', '8', 1),
            ('maxval(z)', 'invalid ordered_array', 'unknown', None, None),
            ('minval(words)', 'valid', 'character', 'default', 0),
            ('minval(v,[.true.])', 'invalid mask_shape', 'real', '8', 0),
            ('sum(a,mask=bad2)', 'invalid mask_shape', 'real', '8', 0),
            ('sum(empty,mask=empty_mask)', 'valid', 'real', 'default', 0),
            ('sum(sum(a,1))', 'valid', 'real', '8', 0),
        ]
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'arrays.f90')
            path.write_text('''subroutine inspect(x,y,b,c,d,n)
use unavailable, only: unknown_arg
intrinsic sum, product, minval, maxval, count, all, any, lbound, ubound
integer, parameter :: ik=4
integer :: i,n
integer, optional :: d
real(8) :: a(2,3), v(2), x(:,:), b(3,*), c(..)
logical(1) :: m(-1:0,3), bad(3,2), bad2(n,4), y(:,:)
complex(8) :: z(3)
character(4) :: words(2)
real :: empty(3:1)
logical :: empty_mask(0)
''' + ''.join(f'print *, {call}\n' for call, *_ in cases) + '''end
program shadow
integer :: sum(2), count(2), ubound(2)
print *, sum(1), count(1), ubound(1)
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
                for (call, expected, category, kind, rank), node in zip(cases, roots):
                    self.assertEqual(node['binding'], 'intrinsic', call)
                    self.assertEqual([node.get('argument_status'), node.get('argument_reason', '')],
                                     [expected.partition(' ')[0], expected.partition(' ')[2]], call)
                    result = node['type']
                    self.assertEqual((result['category'], result.get('kind'), result.get('rank')),
                                     (category, kind, rank), call)

    def test_rank_guard_reductions(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'rank.f90')
            path.write_text('''subroutine inspect(x)
real(8) :: x(..)
select rank (x)
rank (1)
  print *,sum(x,1)
rank (3)
  print *,sum(x,1)
rank (*)
  print *,ubound(x)
rank default
  print *,size(x)
end select
select rank (y=>x)
rank (2)
  print *,sum(y,2)
  block
    integer y(2)
    print *,sum(y)
  end block
end select
print *,sum(x)
end
''')
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--types', '--json', path]
            trees = [e['tree'] for row in map(json.loads, subprocess.check_output(cmd).splitlines())
                     if row['kind'] == 'print' for e in row['expressions']]
            roots = [t['nodes'][t['root']-1] for t in trees]
            self.assertEqual([(n['argument_status'], n['type'].get('rank')) for n in roots],
                             [('valid', 0), ('valid', 2), ('invalid', 1), ('valid', 0),
                              ('valid', 1), ('valid', 0), ('invalid', 0)])
            self.assertEqual(roots[4]['type']['kind'], '8')
            self.assertEqual(roots[5]['type']['category'], 'integer')

    def test_size_arguments(self):
        cases = {
            'a': 'valid', 'array=a,kind=ik,dim=(+2_8)': 'valid', 'a,1,old': 'valid',
            'a(:,1)': 'valid', '[1,2]': 'valid', 'q': 'valid', 'b,1': 'valid', 'c': 'valid',
            'b(:,1)': 'valid', 'a,kind=q(i)': 'unknown kind_unknown',
            'a(1,1)': 'invalid array_required', '1': 'invalid array_required',
            'b': 'invalid assumed_size_dim', 'b,2': 'invalid assumed_size_dim',
            'a,3': 'invalid dim_range', 'a,-1': 'invalid dim_range',
            'a,999999999999999999999': 'invalid dim_range', 'missing,0': 'invalid dim_range',
            'a,.true.': 'invalid dim_integer_scalar', 'a,[1]': 'invalid dim_integer_scalar',
            'a,i,i': 'invalid kind_constant', 'a,kind=1.': 'invalid kind_integer_scalar',
            'a,kind=[4]': 'invalid kind_integer_scalar', 'kind=8': 'invalid association',
            'a,1,dim=2': 'invalid association', 'array=a,1': 'invalid association',
            'a,foo=2': 'invalid association', 'a,1,4,5': 'invalid association',
            'missing': 'unknown array_unknown', 'a,i': 'unknown dim_unknown', 'c,1': 'unknown dim_unknown',
            'a,kind=kind(1)': 'valid', 'a,kind=missing': 'unknown kind_unknown',
            'p': 'unknown array_availability', 'o': 'unknown array_availability',
            'r': 'unknown array_availability', 'z': 'unknown array_availability',
        }
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'size.f90')
            path.write_text('''subroutine probe(b,c,o)
use unavailable, only: missing
intrinsic size
real :: a(2,3), b(2,*), c(..), o(:), r(:)
optional o
pointer r
real, pointer :: p(:)
real, allocatable :: z(:)
integer :: i, old
parameter (old=selected_int_kind(max(1,2)), other=3)
integer, parameter :: ik=4, q(*)=[1,2]
''' + ''.join(f'x=size({args})\n' for args in cases) + '''end
program shadow
integer size(2)
x=size(1)
end
''')
            for source in (path, path.parent):
                cmd = [os.environ['FLINT_NATIVE'], 'tag', '--types', '--json', source]
                trees = [e['tree'] for line in subprocess.check_output(cmd).splitlines()
                         for e in json.loads(line)['expressions'] if e['role'] == 'rhs']
                roots = [t['nodes'][t['root']-1] for t in trees]
                self.assertEqual(len(roots), len(cases)+1)
                self.assertNotIn('argument_status', roots.pop())
                for (args, expected), node in zip(cases.items(), roots):
                    self.assertEqual(node['binding'], 'intrinsic', args)
                    self.assertEqual([node.get('argument_status'), node.get('argument_reason', '')],
                                     [expected.partition(' ')[0], expected.partition(' ')[2]], args)
                    category = 'unknown' if expected.endswith(' association') else 'integer'
                    self.assertEqual(node['type']['category'], category, args)

    def test_size_project_attributes(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / 'data.f90').write_text('''module data
integer, parameter :: ik=4, values(*)=[1,2]
integer, allocatable :: buffer(:)
end module
''')
            (root / 'client.f90').write_text('''program client
use data, only: rk=>ik, values, buffer
print *,size(values,kind=rk),size(buffer)
end
''')
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--types', '--json', root]
            trees = [e['tree'] for row in map(json.loads, subprocess.check_output(cmd).splitlines())
                     if row['kind'] == 'print' for e in row['expressions']]
            a, b = [t['nodes'][t['root']-1] for t in trees]
            self.assertEqual(a['argument_status'], 'valid')
            self.assertEqual(a['type']['kind'], 'rk')
            self.assertEqual(b['argument_status'], 'unknown')
            self.assertEqual(b['argument_reason'], 'array_availability')

    def test_imported_intrinsic_arguments(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / 'fields.f90').write_text('''module fields
integer, parameter :: ck=1
character(kind=ck,len=8) :: label
character(min(9,8),ck) :: other
character(len=8) :: plain
real :: size(3)
complex(8) :: spectrum(4)
logical(1) :: mask(3,2)
integer :: abs(2)
contains
integer function max(i,j)
integer :: i,j
max = i+j
end function
end module
''')
            (root / 'client.f90').write_text('''program demo
use fields
print *, trim(label), trim(other), trim(plain), size(1), max(1,2)
print *, abs(1), real(sqrt(spectrum)), any(mask,dim=2)
end program
''')
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--types', '--compact', root]
            text = subprocess.check_output(cmd, text=True)
            self.assertEqual(text.count('reference[intrinsic] : character(ck)'), 2)
            self.assertIn('reference[intrinsic] : character(trim', text)
            self.assertIn('reference[data] : real(size', text)
            self.assertIn('reference[procedure] : integer(max', text)
            self.assertIn('reference[data] : integer(abs', text)
            self.assertIn('reference[intrinsic] : complex(8) rank=1', text)
            self.assertIn('reference[intrinsic] : real(8) rank=1', text)
            self.assertIn('reference[intrinsic] : logical(1) rank=1', text)

    def test_character_intrinsics(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'strings.f90')
            path.write_text("""subroutine probe(n)
integer :: n
character(6) :: s, t*2, a(2)
character(kind=4,len=3) :: w
print *, adjustl(a), adjustr(w), trim('it''s  '), repeat(ncopies=3,string=t)//'!', trim(s)
print *, repeat(s,0), achar(65,kind=4), char(65), s(2:4), s(3:), a(1)(:2)
print *, len(a,8), len_trim(a), index(a,substring='b',back=.true.,kind=8)
print *, scan('hi','h',[.true.,.false.]), verify(set=' ',string=a), ichar(s(1:1)), iachar('''',8)
print *, lge('a',a), lgt('a','b'), lle('a','b'), llt(string_b='b',string_a='a')
print *, trim(a), repeat(s,-1), repeat(a,2), len(1), len(s,kind=n), adjustl(1)
print *, index(s,w), scan(s,'b',back=1), verify(a,'b',[.true.]), iachar('ab'), char(-1)
print *, repeat(s,n), ichar(trim(s)), reshape(['a'],[2],pad=['xx'])
end
""")
            for source in (path, path.parent):
                cmd = [os.environ['FLINT_NATIVE'], 'tag', '--kind-values', source]
                rows = list(map(json.loads, subprocess.check_output(cmd).splitlines()))
                roots = [t['nodes'][t['root']-1] for r in rows if r['kind'] == 'print'
                         for t in (e['tree'] for e in r['expressions'])]
                types = [n['type'] for n in roots]
                self.assertEqual([t.get('char_length') for t in types[:11]], [6,3,4,7,None,0,1,1,3,4,2])
                self.assertEqual([types[i]['kind_value'] for i in (1,6,11,13,17)], [4,4,8,8,8])
                self.assertEqual([t['rank'] for t in types[11:19]], [0,1,1,1,1,0,0,1])
                self.assertEqual([n.get('argument_status') for n in roots[11:]],
                                 ['valid']*11 + ['invalid']*11 + ['unknown']*2 + ['invalid'])

            Path(tmp, 'provider.f90').write_text('''module provider
character(7) :: label, code*1, names(2)
end module
''')
            path.write_text('''program app
use provider, only: s=>label, code, names
print *, adjustl(s), code, max(code,s), minval(names), trim(s), repeat(s,1000000000)
end
''')
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--kind-values', tmp]
            rows = map(json.loads, subprocess.check_output(cmd).splitlines())
            types = [t['nodes'][t['root']-1]['type'] for r in rows if r['kind'] == 'print'
                     for t in (e['tree'] for e in r['expressions'])]
            self.assertEqual([t.get('char_length') for t in types], [7,1,7,7,None,None])

    def test_shape_and_predicates(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'shape.f90')
            path.write_text('''subroutine probe(x)
use, intrinsic :: ieee_arithmetic, only: finite => ieee_is_finite, ieee_is_nan
real(8) :: x(4)
integer :: dims(2)
print *, huge(x), finite(x), ieee_is_nan(1), huge(.true.)
print *, reshape(x,[2,2]), reshape(x,dims), reshape(x,[5]), reshape(x,[-1])
print *, reshape(x,[2,3],pad=[1._8],order=[2,1]), reshape(x,[2,2],order=[1,1])
print *, reshape(x,[5],pad=[1.]), reshape(x,[0]), reshape(x,[integer::])
end
subroutine other
print *, ieee_is_nan(0.)
end
''')
            for source in (path, path.parent):
                cmd = [os.environ['FLINT_NATIVE'], 'tag', '--kind-values', source]
                rows = list(map(json.loads, subprocess.check_output(cmd).splitlines()))
                roots = [t['nodes'][t['root']-1] for r in rows if r['kind'] == 'print'
                         for t in (e['tree'] for e in r['expressions'])]
                self.assertNotEqual(roots[-1].get('binding'), 'intrinsic')
                self.assertEqual([n.get('argument_status') for n in roots[:-1]],
                                 ['valid', 'valid', 'invalid', 'invalid', 'valid', 'unknown', 'invalid',
                                  'invalid', 'valid', 'invalid', 'invalid', 'valid', 'invalid'])
                self.assertEqual([roots[i]['type']['rank'] for i in (0, 1, 4, 5, 8)], [0, 1, 2, 2, 2])
                self.assertEqual(roots[1]['type']['category'], 'logical')
                self.assertEqual([roots[i]['type']['kind_value'] for i in (0, 4, 8)], [8]*3)

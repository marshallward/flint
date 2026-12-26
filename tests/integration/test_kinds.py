import json
import os
import subprocess
import tempfile
from pathlib import Path
import unittest


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
class KindsTests(unittest.TestCase):
    def test_kind_inquiries(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'queries.f90')
            path.write_text('''program demo
use iso_c_binding, only: c_null_char
integer, parameter :: dp=selected_real_kind(r=100,p=15), ik=selected_int_kind(9)
integer, parameter :: lk=kind(.true.), dk=kind(0.d0)
real(dp) :: x
integer, parameter :: k=kind(x)
real(k) :: y
real(selected_real_kind(6)) :: z
print *, x,y,z,1_ik,1_lk,1_dk,real(1,kind(x)),int(1,selected_int_kind(10))
print *, kind(x),selected_real_kind(r=400),selected_logical_kind(bits=17)
print *, selected_char_kind('iso_10646 '),selected_char_kind(name='Ascii')
print *, selected_real_kind(radix=10),selected_real_kind(90),selected_int_kind(unknown)
print *, selected_real_kind(),selected_int_kind(1.),selected_logical_kind([1]),selected_char_kind(1)
print *, 'abc'//c_null_char
call take(x)
call take(z)
contains
subroutine take(a)
real(selected_real_kind(15)) :: a
end subroutine
end program
''')
            def analyze(source, *flags):
                cmd = [os.environ['FLINT_NATIVE'], 'tag', '--kind-values', *flags, source]
                rows = list(map(json.loads, subprocess.check_output(cmd).splitlines()))
                nodes = [t['nodes'][t['root']-1] for r in rows if r['kind'] == 'print'
                         for t in (e['tree'] for e in r['expressions'])]
                return nodes, [r['argument_status'] for r in rows if r['kind'] == 'call']
            for source in (path, path.parent):
                nodes, calls = analyze(source)
                self.assertEqual([n['type'].get('kind_value') for n in nodes[:8]], [8,8,4,4,4,8,8,8])
                self.assertEqual([n['type'].get('inquiry_value') for n in nodes[8:16]],
                                 [8,10,4,4,1,None,None,None])
                self.assertEqual(nodes[8]['type']['kind_value'], 4)
                self.assertEqual([n['argument_status'] for n in nodes[16:20]], ['invalid']*4)
                self.assertEqual(nodes[-1]['type']['kind_value'], 1)
                self.assertEqual(calls, ['valid','invalid'])
                nodes, calls = analyze(source, '--processor=standard')
                self.assertFalse(any('inquiry_value' in n['type'] for n in nodes))
                self.assertEqual(calls, ['unknown','unknown'])
                nodes, _ = analyze(source, '-fdefault-real-8', '-fdefault-integer-8')
                self.assertEqual([n['type'].get('kind_value') for n in nodes[:8]], [8,8,4,4,8,16,8,8])
            config = Path(tmp, 'processor.toml')
            config.write_text('integer_9 = 7\nreal_15_307 = 11\nlogical_32 = 9\nascii = 3\n')
            nodes, _ = analyze(path, '--processor-file',config)
            self.assertEqual([nodes[i]['type'].get('inquiry_value') for i in [8,10,12]], [11,9,3])

    def test_kind_query_scope(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / 'provider.f90').write_text('''module kinds
integer, parameter :: wp=selected_real_kind(p=15,radix=2)
real(wp) :: sample
interface pick
module procedure single,wide
end interface
contains
integer function single(a)
real(selected_real_kind(6)) :: a
end function
logical function wide(a)
real(kind(sample)) :: a
end function
end module
''')
            client = root / 'client.f90'
            client.write_text('''program client
use kinds, only: x=>sample, pick, precision=>wp
integer, parameter :: wp=4
real(kind(x)) :: y
real(precision) :: z
print *, y,z,pick(y),pick(1._wp)
end program
''')
            def outputs(src):
                cmd = [os.environ['FLINT_NATIVE'], 'tag', '--kind-values', src]
                return [t['nodes'][t['root']-1] for r in map(json.loads, subprocess.check_output(cmd).splitlines())
                        if r['kind'] == 'print' for t in (e['tree'] for e in r['expressions'])]
            nodes = outputs(root)
            self.assertEqual([n['type'].get('kind_value') for n in nodes[:2]], [8, 8])
            self.assertEqual([n['type']['category'] for n in nodes[2:]], ['logical', 'integer'])
            client.write_text('''program demo
integer, parameter :: selected_real_kind(1)=[8]
integer, parameter :: rk=selected_real_kind(1)
real(rk) :: z
print *,z,selected_real_kind(1)
end program
''')
            for src in (client, root):
                nodes = outputs(src)
                self.assertNotIn('kind_value', nodes[0]['type'])
                self.assertNotIn('inquiry_value', nodes[1]['type'])

    def test_linked_selector_and_storage_sizes(self):
        with tempfile.TemporaryDirectory() as tmp:
            Path(tmp, 'parent.f90').write_text('''module parent
use iso_fortran_env, only: int64
use iso_c_binding, only: small => c_int8_t, c_int16_t, c_float_complex
implicit none
private
integer, parameter :: idx = int64
complex*16 :: z
integer(small) :: b
integer(c_int16_t) :: h
complex(c_float_complex) :: c
end module
''')
            Path(tmp, 'child.f90').write_text('''submodule(parent) child
contains
subroutine probe
integer*2 :: a(4)
print *, size(a,kind=idx), size(a,kind=int64), z, b, h, c, a, kind(z)
end subroutine
end submodule
''')
            for model in ('gfortran', 'standard'):
                cmd = [os.environ['FLINT_NATIVE'], 'tag', '--kind-values', '--processor='+model, tmp]
                rows = list(map(json.loads, subprocess.check_output(cmd).splitlines()))
                roots = [t['nodes'][t['root']-1] for r in rows if r['kind'] == 'print'
                         for t in (e['tree'] for e in r['expressions'])]
                self.assertEqual([n.get('argument_status') for n in roots[:2]], ['valid', 'valid'])
                self.assertEqual([n['type'].get('kind_value') for n in roots],
                                 [8,8,8,1,2,4,2,4] if model == 'gfortran' else [None]*8)
                self.assertEqual(roots[-1]['type'].get('inquiry_value'), 8 if model == 'gfortran' else None)

    def test_processor_kinds(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'target.f90')
            path.write_text('''program demo
use iso_fortran_env
use iso_c_binding, only: ci=>c_int
integer, parameter :: ilp=int32
integer(ilp) :: n
print *, 1, .true., 2., 3.d0, 'x', n, n-1, 1_int32, 1_ci
call take(n-1)
call dbl(1.)
contains
subroutine take(i)
integer(ilp) :: i
end subroutine
subroutine dbl(r)
double precision :: r
end subroutine
end program
''')
            cli = [os.environ['FLINT_NATIVE'], 'tag', '--kind-values']
            config = Path(tmp, 'target.toml')
            config.write_text('# partial target\ndefault_integer = 7\nint32 = 7\nc_int = 3\n')
            for source in (path, path.parent):
                def check(flags, expected, statuses):
                    rows = list(map(json.loads, subprocess.check_output(cli + flags + [source]).splitlines()))
                    types = [t['nodes'][t['root']-1]['type'] for r in rows if r['kind'] == 'print'
                             for t in (e['tree'] for e in r['expressions'])]
                    self.assertEqual(types[5]['kind'], 'ilp')
                    self.assertEqual([t.get('kind_value') for t in types], expected)
                    self.assertEqual([r['argument_status'] for r in rows if r['kind'] == 'call'], statuses)
                check([], [4, 4, 4, 8, 1, 4, 4, 4, 4], ['valid', 'invalid'])
                check(['--processor=standard'], [None]*9, ['unknown', 'invalid'])
                check(['-fdefault-integer-8', '-fdefault-real-8', '--processor', 'gfortran'],
                      [8, 8, 8, 16, 1, 4, 8, 4, 4], ['invalid', 'invalid'])
                check(['-fdefault-double-8', '-fdefault-real-8'],
                      [4, 4, 8, 8, 1, 4, 4, 4, 4], ['valid', 'valid'])
                check(['--processor-file', config], [7, None, None, None, None, 7, 7, 7, 3], ['valid', 'invalid'])
            for text in ('', 'bad=4', 'int32=0', 'int32=4\nint32=8', 'int32=4x'):
                config.write_text(text)
                result = subprocess.run(cli + ['--processor-file', config, path], capture_output=True)
                self.assertEqual(result.returncode, 2)
                self.assertIn(b'target.toml', result.stderr)

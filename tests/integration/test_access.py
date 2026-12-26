import json
import os
import subprocess
import tempfile
from pathlib import Path
import unittest


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
class AccessTests(unittest.TestCase):
    def test_direct_dependencies(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'deps.F90')
            path.write_text('''#define TWICE(x) x+x
program demo
integer :: i,x,y,a(10),b(10)
x=1; y=x
x=TWICE(x)
if (y>0) a(I)=b(i)+x
y=x
call work(y)
x=y
x=missing(y)
y=abs(x)
end program
''')
            def report(*options):
                cmd = [os.environ['FLINT_NATIVE'], 'tag', '--json', '--cpp', *options, path]
                return list(map(json.loads, subprocess.check_output(cmd).splitlines()))
            rows = report('--dependencies')
            self.assertEqual(rows[3]['accesses'][1]['previous_write'], rows[2]['statement'])
            twice = rows[4]['accesses'][1:]
            self.assertEqual([x['previous_write'] for x in twice], [rows[2]['statement']]*2)
            self.assertEqual(twice[0]['span'], twice[1]['span'])
            self.assertNotEqual(twice[0]['token'], twice[1]['token'])
            self.assertEqual(report('--dependencies', '-L', '5'), rows[4:5])
            guarded = rows[5]
            self.assertEqual([x['name'] for x in guarded['accesses']], ['y','a','I','b','i','x'])
            self.assertEqual(guarded['accesses'][2]['declaration_token'], guarded['accesses'][4]['declaration_token'])
            self.assertEqual([e['kind'] for e in guarded['dependencies']],
                             ['condition','selector','value','selector','value'])
            self.assertEqual({e['to'] for e in guarded['dependencies']}, {guarded['accesses'][1]['token']})
            for row in rows[5:]:
                self.assertFalse(any('previous_write' in x for x in row['accesses']))
            problems = report('--unresolved')
            self.assertEqual([r['line'] for r in problems], [8,10])
            self.assertEqual([[x['reason'] for x in r['accesses']] for r in problems],
                             [['call_target','argument_effect'], ['ambiguous_reference','argument_effect']])
            self.assertTrue(rows[10]['accesses'][1]['intrinsic'])

    def test_dependency_project_targets(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root/'provider.f90').write_text('''module provider
integer, dimension(2,3) :: a[*],b
contains
subroutine update()
a(1,1)=b(1,1)
end subroutine
end module
''')
            (root/'client.f90').write_text('''program main
use provider, only: alias=>a, run=>update
call run()
print *, alias(1,1)
print *, unknown
print *, alias(1,1)[1]
print *, alias(1,1)[1,]
end program
''')
            def report(mode):
                cmd = [os.environ['FLINT_NATIVE'], 'tag', mode, '--json', root]
                return list(map(json.loads, subprocess.check_output(cmd).splitlines()))
            entities = next(row['entities'] for row in report('--access') if 'entities' in row)
            self.assertEqual(entities[0]['shape_tokens'], entities[1]['shape_tokens'])
            self.assertNotEqual(entities[0]['token'], entities[1]['token'])
            rows = report('--dependencies')
            self.assertIn('project_subroutine', rows[2]['accesses'][0])
            self.assertEqual(rows[3]['accesses'][0]['project_object'], entities[0]['project_object'])
            issues = [r for r in report('--unresolved') if r['path'].endswith('client.f90')]
            self.assertEqual(rows[5]['accesses'][0]['project_object'], entities[0]['project_object'])
            self.assertEqual([r['line'] for r in issues], [5,7])
            self.assertEqual(issues[0]['accesses'][0]['reason'], 'missing_binding')
            self.assertTrue(issues[1]['parse_incomplete'])

    def test_statement_access(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'access.f90')
            data = b'''program demo
integer :: i,n,ios
type cell
real, allocatable :: value(:)
end type
type(cell) :: c(3)
real, allocatable :: b(:)
allocate(c(i)%value(0:n),b(max(n,1)),stat=ios)
c(i)%value(i) = b(i) + b(i)
if (i>0) call work(b(i), k=n)
select case(i)
case (:2, 4:5, 9:)
read (*,*,iostat=ios) b(i)
case default
write (*,*) b(i)
end select
where (b>0) b=b+1
if (ios==0) deallocate(c(i)%value,b)
end
'''
            path.write_bytes(data)
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--access', '--json', path]
            rows = {r['line']: r for r in map(json.loads, subprocess.check_output(cmd).splitlines())}
            for line in range(8,19):
                self.assertEqual(rows[line]['expression_coverage'], 'complete', line)
            def nodes(line):
                return [n for e in rows[line]['expressions'] for n in e['tree']['nodes'] if n['kind']=='name']
            def accesses(line):
                return [(data[slice(*n['span'])].decode(), n['access']) for n in nodes(line)]
            self.assertEqual(accesses(8), [('c','base'), ('i','read'), ('value','allocate'), ('n','read'),
                                            ('b','allocate'), ('max','call'), ('n','argument'), ('ios','write')])
            self.assertEqual(accesses(9), [('c','base'), ('i','read'), ('value','write'), ('i','read'),
                                            ('b','read'), ('i','read'), ('b','read'), ('i','read')])
            self.assertEqual(len({n['token'] for n in nodes(9)}), 8)
            self.assertEqual(len({n['declaration_token'] for n in nodes(9)}), 4)
            self.assertEqual(accesses(10), [('i','read'), ('work','call'), ('b','argument'), ('i','read'), ('n','argument')])
            self.assertEqual([e['role'] for e in rows[12]['expressions']],
                             ['case_upper','case_lower','case_upper','case_lower'])
            self.assertEqual(accesses(13), [('ios','write'), ('b','write'), ('i','read')])
            self.assertEqual(accesses(15), [('b','read'), ('i','read')])
            self.assertEqual(accesses(17), [('b','read'), ('b','write'), ('b','read')])
            self.assertEqual(accesses(18)[-2:], [('value','deallocate'), ('b','deallocate')])

    def test_project_access_identity(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / 'a.f90').write_text('''module a
integer :: count
contains
subroutine increment()
count=count+1
end subroutine
end module
''')
            (root / 'b.f90').write_text('''program b
use a, only: n=>count
print *, n
block
integer :: n
n=1
end block
end program
''')
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--access', '--json', root]
            rows = list(map(json.loads, subprocess.check_output(cmd).splitlines()))
            uses = [n for r in rows for e in r['expressions'] for n in e['tree']['nodes'] if 'access' in n]
            self.assertEqual([n['access'] for n in uses], ['write','read','read','write'])
            self.assertEqual(len({tuple(n['project_object']) for n in uses[:3]}), 1)
            self.assertNotEqual(uses[2]['project_object'], uses[3]['project_object'])
            self.assertNotIn('declaration_token', uses[2])

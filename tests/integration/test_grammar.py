import json
import os
import subprocess
import tempfile
from pathlib import Path
import unittest


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
class GrammarTests(unittest.TestCase):
    def test_format_grammar(self):
        valid = ['()', '(/,2(I4.2,1x),-1PE12.4E3,*(g0,:,","))',
                 "(DT'it''s'(1,-2,+3),A,AT,LZS,LZP,LZ,EX12.3E2)",
                 '(BN,BZ,DC,DP,RU,RD,RZ,RN,RC,RP,SS,SP,S,T3,TL2,TR1,3/)',
                 '(B8,O6,Z4,F8.2,EN9.2,ES10.2,G12.3,L1,A4,D9.1)', '(2hxh,i2)']
        invalid = ['(i)', '(f8)', '(i2,)', '(0i3)', '(i2a3)', '(*(1x))', '(*(i1),i2)',
                   '(2(*(i1)))', '(2x,dt(1,))', '(+2i3)', '(tl0)', '(i3.2e1)', '(' * 70 + 'i2' + ')' * 70]
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'formats.f90')
            path.write_text(''.join(f'{n} format{spec}\n' for n,spec in enumerate(valid+invalid,1)))
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--json', path]
            rows = list(map(json.loads,subprocess.check_output(cmd).splitlines()))
            self.assertEqual([x['format']['complete'] for x in rows], [True]*len(valid)+[False]*len(invalid))
            fmt = rows[1]['format']
            self.assertEqual([x['code'] for x in fmt['items']], ['/','group','i','x','p','e','unlimited','g',':','string'])
            def field(spec,i,key):
                a,b = spec['items'][i][key]
                return spec['text'][a-1:b]
            self.assertEqual(field(fmt,4,'parameter'), '-1')
            self.assertEqual(field(fmt,5,'exponent'), '3')
            self.assertEqual(field(rows[2]['format'],0,'values'), '1,-2,+3')
            self.assertEqual(field(rows[2]['format'],0,'string'), "'it''s'")
            self.assertEqual([x['feature'] for x in map(json.loads,subprocess.check_output(
                [*cmd,'--std=f2003']).splitlines())], ['unlimited-format','format-at','format-leading-zero',
                'format-leading-zero','format-leading-zero','format-ex','format-h'])
            path.write_text("  100 FORMAT(3I5,1X,\n     1 4HX = ,F8.2)\n")
            fmt=json.loads(subprocess.check_output([*cmd,'--fixed-form']))['format']
            self.assertTrue(fmt['complete'])
            self.assertEqual(field(fmt,2,'string'), 'X = ')

    def test_shared_statement_readers(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'parts.f90')
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--grammar', '--access', '--json', path]

            def read(code):
                path.write_text(code)
                return {r['line']: r for r in map(json.loads, subprocess.check_output(cmd).splitlines())}

            rows = read('''subroutine run()
implicit integer(kind=4)(i-n), real(a-h,o-z)
common /pool/ a(max(1,n),2), b /other/ x
real :: a, b, x
equivalence (b,a(1,1))
data ((a(i,j),i=1,2),j=1,2) /4*0/
call obj(i)%run(x=f(1,2),*10)
allocate(real(8) :: obj(i)%a(0:n)[*],stat=s)
deallocate(obj(i)%a,errmsg=msg)
nullify(obj(i)%p)
write(*,fmt=fmt,iostat=s) (a(i,1),i=1,n)
inquire(iolength=n) a
sync images(*,stat=s)
do i=1,max(2,n),2
if (i>1) call work(a)
end do
select case(i)
case(1:3,5)
stop 2,quiet=.true.
end select
10 return
end
''')
            for line, rule in enumerate([866,876,0,873,840,1521,929,944,942,1211,1230,1170,1122,1141,
                                         1134,1143,1144,1162,1145,1545], 2):
                if rule:
                    grammar = rows[line]['grammar']
                    self.assertEqual(grammar['rule'], rule, line)
                    self.assertTrue(grammar['complete'], line)

            def parts(line):
                return [part.get('rule') for part in rows[line]['grammar']['parts']]

            self.assertEqual(parts(3), [None,877,814,877,None,877])
            self.assertEqual(parts(5), [874,875,875])
            self.assertEqual(parts(6), [841,842,843,844,843,844,846,847])
            self.assertEqual(parts(7), [1522,1523,1523,1525])
            self.assertEqual(parts(8), [None,933,937,939,940,930])
            self.assertEqual(parts(9), [934,945])
            self.assertEqual(parts(11), [1213,1213,1213,1217,1218,1219])
            self.assertEqual(parts(13), [1171,1169])
            self.assertEqual(parts(18), [1148,1148])
            expr = rows[12]['expressions'][-1]['tree']['nodes'][0]
            self.assertEqual(expr['type']['rank'], 2)
            self.assertEqual(expr['declaration_token'], rows[4]['entities'][0]['token'])
            bad = ['call f(a,)', 'call f(*bad)', 'allocate(a,stat=)', 'deallocate(a,mold=b)', 'nullify()',
                   'common /x/ a,', 'equivalence (a)', 'data a /2*/', 'write(*,*) (a(i),i=1)',
                   'sync images(*,stat=s,stat=t)', 'inquire(iolength=n)', 'implicit real()']
            rows = read('subroutine bad()\n' + '\n'.join(bad) + '\nend\n')
            for line, text in enumerate(bad, 2):
                self.assertFalse(rows[line]['grammar']['complete'], text)
                self.assertNotEqual(rows[line]['expression_coverage'], 'complete', text)

    def test_default_is_a_legal_selector_name(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'selector.f90')
            path.write_text('''subroutine run
integer, parameter :: default = 4
character(kind=default,len=10) :: path
character(len=10) :: ordinary
open(unit=1,file=path)
open(unit=1,file=ordinary)
end
''')
            for source in (path, tmp):
                cmd = [os.environ['FLINT_NATIVE'], 'tag', '--grammar', '--types', source]
                rows = map(json.loads, subprocess.check_output(cmd).splitlines())
                files = [e for r in rows for e in r['expressions'] if e['role'] == 'file']
                self.assertEqual([e['requires']['type_check'] for e in files], ['unknown', 'agrees'])

    def test_grammar_inquiries(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'forms.f90')
            def read(text):
                path.write_text(text)
                cmd = [os.environ['FLINT_NATIVE'], 'tag', '--grammar', '--types', path]
                return {r['line']: r for r in map(json.loads, subprocess.check_output(cmd).splitlines())}
            rows = read('''module m
use ops, only: operator(.plus.) => operator(.sum.)
implicit none(type,external)
type, abstract, extends(base) :: box(k)
integer, kind :: k
real(k),allocatable :: x(:,:)
procedure(iface),pointer,nopass :: f=>null()
contains
private
procedure(iface),deferred,pass(self) :: get
generic,public :: read(formatted)=>readit
final :: bye
end type BOX
interface operator(+)
module procedure add
end interface operator(+)
contains
subroutine act(a)
integer,intent(in) :: a(0:3,*)
integer, pointer :: b(:,:)
outer: do i=1,n
if (i>1) cycle outer
exit outer
end do outer
if (1) print *, 1
b(0:n,1:2)=>pool
allocate(b(0:n,1:2),stat=i)
end subroutine act
end module m
''')
            def grammar(i):
                return rows[i]['grammar']
            def rules(i):
                return [p.get('rule') for p in grammar(i)['parts']]
            self.assertEqual(rows[1]['scope_parts']['specification'], [2,16])
            self.assertEqual(rows[1]['scope_parts']['subprograms'], [17,28])
            self.assertEqual(rows[4]['scope_parts']['components'], [6,7])
            self.assertEqual(rows[4]['scope_parts']['bindings'], [8,12])
            self.assertEqual(rows[14]['scope_parts']['interfaces'], [15,15])
            self.assertEqual(rows[18]['scope_parts']['execution'], [21,27])
            self.assertEqual(rules(2)[-2:], [1414,1415])
            self.assertEqual(rules(3)[-2:], [869,869])
            self.assertEqual(rules(5), [734,733])
            self.assertEqual(rules(7)[-2:], [1517,806])
            self.assertEqual(rules(10), [1516,752,752,None])
            self.assertIn(1509, rules(11))
            self.assertEqual([grammar(i)['rule'] for i in (4,9,12,13,16)], [727,747,753,730,1504])
            self.assertEqual(rows[19]['entities'][0]['shape']['rule'], 824)
            self.assertEqual([grammar(i)['target'] for i in (22,23)], [21,21])
            self.assertEqual(grammar(24)['opening'], 21)
            self.assertEqual(rows[25]['expressions'][0]['requires']['type_check'], 'conflict')
            self.assertEqual(rules(26)[1:-1], [1037,938,1037,938])
            self.assertEqual(rules(27), [933,936,938,936,938,930])
            rows = read('''subroutine test(x)
implicit real*8 (a-h,o-z)
integer :: x(..),a(0:),b([1,2]:n),c(*),d(*,*),e(:,3)
namelist /one/ a,b, /two/ c
allocate(a([1,2]:n))
outer: do
exit missing
end do wrong
p(0:,1:n)=>x
if (.true.) print *,1
if (unknown()) print *,2
end subroutine
''')
            self.assertEqual(rules(2), [867,868,868])
            shapes = [e['shape'] for e in rows[3]['entities']]
            self.assertEqual([s.get('rule') for s in shapes], [827,820,815,825,826,None])
            self.assertEqual([s['vector_rule'] for s in shapes[1:3]], [821,818])
            self.assertEqual(rules(4), [None,872,872,None,872])
            self.assertEqual(rules(5), [933,937,939])
            self.assertFalse(grammar(7)['matches'])
            self.assertFalse(grammar(8)['matches'])
            self.assertFalse(grammar(9)['complete'])
            self.assertEqual([rows[i]['expressions'][0]['requires']['type_check'] for i in (10,11)],
                             ['agrees','unknown'])
            rows = read('''type :: t
private
integer :: i
contains
procedure, nopass :: f=>work
procedure, bogus :: nope
end type t
enum, bind(c) :: color
enumerator :: red=1,blue
end enum
enumeration type :: shape
enumerator :: circle,square
end enumeration type shape
end
''')
            self.assertEqual(rows[1]['implicit_program_parts']['specification'], [1,13])
            self.assertEqual(rows[1]['scope_parts']['components'], [3,3])
            self.assertEqual(grammar(2)['rule'], 745)
            self.assertEqual(rules(5), [752,750])
            self.assertFalse(grammar(6)['complete'])
            self.assertEqual([grammar(i)['rule'] for i in range(8,14)], [760,761,763,767,768,769])

    def test_procedure_headers(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'headers.f90')
            path.write_text('''module example
integer, parameter :: elemental=4
contains
real(kind=elemental) function f(result,bind) bind(c,name="f"//"_c") result(y)
integer :: result,bind
intent(in) :: result,bind
y=1
end function
real elemental function g(x) result(z)
real, intent(in) :: x
z=x
end function
character*8 function label()
end function
character*(n+1) function other(n)
end function
subroutine s(bind,*)
entry alt(*)
end subroutine
end module
''')
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--grammar', '--types', '--json', path]
            rows = {r['line']: r for r in map(json.loads, subprocess.check_output(cmd).splitlines())}
            h = rows[4]['header']
            self.assertTrue(h['complete'])
            self.assertNotIn('elemental', h)
            self.assertEqual(h['result_type'], h['prefix'])
            self.assertGreater(h['result_token'], h['binding'][1])
            kind, name = rows[4]['expressions']
            self.assertEqual([kind['role'], name['role']], ['kind', 'bind_name'])
            self.assertEqual(h['bind_name'], [name['first'], name['last']])
            self.assertTrue(rows[6]['grammar']['complete'])
            self.assertEqual(rows[6]['grammar']['parts'][0]['rule'], 828)
            h = rows[9]['header']
            self.assertTrue(h['elemental'])
            self.assertEqual(h['result_type'], [h['prefix'][0]] * 2)
            for line in (13, 15):
                self.assertEqual([e['role'] for e in rows[line]['expressions']], ['length'])
            for line, rule in [(17, 1538), (18, 1544)]:
                self.assertTrue(rows[line]['header']['complete'])
                self.assertEqual(rows[line]['header']['rule'], rule)

    def test_statement_grammar(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'grammar.f90')
            path.write_text('''program p
integer :: i,j,a(2,3),n,u
dimension b(0:max(2,n))
character*8 :: s*(n+1)
type(box(k=4,l=n)) :: z
data ((a(i,j),integer(8)::i=1,2),j=1,3)/6*0/,n/1/
f(x)=x+1
a(i,j)=0
b(i)=f(i)
read(u,*,iostat=n) ((a(i,j),i=1,2),j=1,3)
inquire(unit=u,opened=flag,size=n)
inquire(iolength=n) (b(i),i=1,2)
wait(unit=u,id=j,iostat=n)
if(n>0) rewind u
select rank(t=>b)
rank(1)
end select
select type(q=>z)
type is (real(kind=8))
end select
print '(a)', 'first &
    second'
end program
''')
            cmd=[os.environ['FLINT_NATIVE'],'tag','--json',path]
            def rows(*args):
                return {r['line']:r for r in map(json.loads,subprocess.check_output([*cmd,*args]).splitlines())}
            result=rows('--access')
            def roles(line):
                return [e['role'] for e in result[line]['expressions']]
            self.assertEqual(roles(3), ['lower_bound','upper_bound'])
            self.assertEqual(roles(4), ['length','length'])
            self.assertEqual(roles(5), ['type_parameter','type_parameter'])
            self.assertEqual(roles(6), ['data_object','kind','loop_variable','loop_start','loop_end',
                                        'loop_variable','loop_start','loop_end','data_repeat','data_value',
                                        'data_object','data_value'])
            data = rows('--grammar', '--access')[6]
            outer, inner = [part['value'][0] for part in data['grammar']['parts']
                            if part['role'] == 'implied_do']
            # The declaration reader emits the kind selector inside the inner loop.
            self.assertEqual([e.get('implied_index') for e in data['expressions']],
                             [inner]*5 + [outer]*3 + [None]*4)
            self.assertEqual([e['data_set'] for e in data['expressions']], [1]*10 + [2]*2)
            self.assertTrue(result[7]['header']['candidate'])
            self.assertEqual(result[7]['header']['rule'],1547)
            for line in (8,9):
                self.assertNotIn('header',result[line])
            self.assertEqual(roles(12), ['iolength','output','loop_variable','loop_start','loop_end'])
            self.assertEqual(roles(14), ['condition','unit'])
            self.assertEqual(roles(15), ['association'])
            self.assertEqual(roles(16), ['rank'])
            self.assertEqual(roles(19), ['kind'])
            self.assertEqual(result[21]['expressions'][1]['tokens'], ["'first second'"])
            deps=rows('--dependencies')
            self.assertEqual([a['access'] for a in deps[11]['accesses']][1:], ['write','write'])
            self.assertEqual([a['access'] for a in deps[13]['accesses']][1:], ['read','write'])
            self.assertEqual(deps[10]['accesses'][2]['access'],'write')
            self.assertIn('index_token',deps[6]['accesses'][1])
            self.assertNotIn('index_token',deps[10]['accesses'][3])
            path.write_text('''submodule (parent:child) grand
interface operator(+)
module procedure add_a,add_b
end interface
contains
module function add_a(a,b) result(c)
end function
end submodule
''')
            result=rows()
            self.assertEqual([r['header']['rule'] for r in result.values() if 'header' in r], [1417,1503,1506,1533])
            self.assertIn('parent_token',result[1]['header'])
            self.assertIn('result_token',result[6]['header'])
            path.write_text('''implicit integer(kind=4) (i-n), real(a-h,o-z)
common /first/ a(0:n), b /second/ c(4)
equivalence (a(2),c(1)),(b,a(3))
assign 10 to i
go to i,(10,20)
10 if(i) 10,20,30
20 pause 123
30 call handlers(i)%work(x,*10)
end
''')
            result=rows('--tree')
            self.assertTrue(all(x['expression_coverage']=='complete' for x in result.values()))
            self.assertEqual(roles(1), ['kind'])
            self.assertEqual(roles(2), ['lower_bound','upper_bound','upper_bound'])
            self.assertEqual(roles(3), ['selector']*3)
            self.assertEqual([roles(i) for i in range(4,9)], [['label_variable'],['assigned_label'],
                ['condition'],['pause_code'],['selector','argument']])
            path.write_text('''data (x(i),i=1)/1/
data x / 1
read(*,*) (a(i),i=1,2,3,4)
write(*,*) (a(i),integer :: i=1,2)
print *, (f(x=1))
''')
            result=rows('--tree')
            for line in range(1,5):
                self.assertNotEqual(result[line]['expression_coverage'],'complete')
            self.assertEqual(roles(5),['output'])

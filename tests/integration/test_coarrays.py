import json
import os
import subprocess
import tempfile
from pathlib import Path
import unittest


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
class CoarraysTests(unittest.TestCase):
    def test_coarray_controls(self):
        source = """program p
integer :: i,j,s
real, codimension[0:max(1,i),j:*] :: a(3), b
integer, allocatable :: c(:)[:,:]
allocate(c(1:i)[j,0:*],stat=s)
sync images(*,stat=s)
if(i>1) sync images([i,j],errmsg=msg)
form team(i,t,new_index=j,stat=s)
outer: change team(t,alias[0:*]=>a,stat=s)
alias(1)[i]=b[j]
end team(stat=s) outer
lock(l[i],acquired_lock=got,stat=s)
event wait(ev,until_count=i)
notify wait(n,until_count=i)
print *, lcobound(a), ucobound(a,1,kind=8), num_images(), this_image(), this_image(a), image_index(b,[i,j])
print *, alias, this_image(team=t), this_image(coarray=b,dim=1)
codimension :: d[*], e[2,*]
fail image
sync all
sync memory()
event post(ev[i])
unlock(l)
critical(stat=s)
end critical
"""
        bad = ['integer :: q[:,*]', 'integer :: r[1:]', 'integer :: v[*,2]', 'integer :: z[1,,*]',
               'allocate(c(1)[:])', 'sync images()', 'sync images(stat=s)', 'sync all(stat=s,stat=s)',
               'form team(1)', 'event post(ev,until_count=1)', 'unlock(l,acquired_lock=x)', 'sync team(t,)']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'controls.f90')
            path.write_text(source + '\n'.join(bad) + '\nend\n')
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--json', path]
            def rows(*args):
                return {r['line']:r for r in map(json.loads, subprocess.check_output([*cmd, *args]).splitlines())}
            data = rows('--access')
            def roles(line):
                return [x['role'] for x in data[line]['expressions']]
            a,b = data[3]['entities']
            self.assertEqual(a['coshape_tokens'], b['coshape_tokens'])
            self.assertEqual(a['corank'], 2)
            self.assertTrue(data[4]['coshapes'][0]['deferred'])
            self.assertEqual(roles(5), ['allocate','lower_bound','upper_bound','upper_cobound','lower_cobound','stat'])
            self.assertIn('all_images_token', data[6])
            self.assertEqual(roles(7), ['condition','image_set','errmsg'])
            self.assertEqual(roles(8), ['team_number','team_variable','new_index','stat'])
            self.assertEqual(roles(9), ['team','lower_cobound','team_association','stat'])
            self.assertEqual(roles(11), ['stat'])
            self.assertEqual(roles(13), ['event_variable','until_count'])
            self.assertEqual(roles(14), ['notify_variable','until_count'])
            self.assertEqual([x['corank'] for x in data[17]['coshapes']], [1,2])
            self.assertNotIn('image_control_token', data[18])
            for line in [5,6,7,8,9,11,12,13,19,20,21,22,23,24]:
                self.assertIn('image_control_token', data[line])
            for line,stmt in enumerate(bad,25):
                self.assertNotEqual(data[line]['expression_coverage'], 'complete', stmt)
            def root(e):
                return e['tree']['nodes'][e['tree']['root']-1]
            types = [root(e)['type'] for e in data[15]['expressions']]
            self.assertEqual([x['rank'] for x in types], [1,0,0,0,1,0])
            self.assertEqual(types[1]['kind'], '8')
            self.assertEqual([root(e)['type']['rank'] for e in data[16]['expressions'][1:]], [0,0])
            deps = rows('--dependencies')
            self.assertEqual([a['access'] for a in deps[12]['accesses']], ['update','read','write','write'])
            self.assertEqual([('image_token' in a) for a in deps[10]['accesses']], [True,False,True,False])
            self.assertEqual(deps[10]['accesses'][0]['associate_token'],data[9]['expressions'][2]['associate_token'])
            self.assertNotIn('associate_token', deps[16]['accesses'][0])
            self.assertEqual([r['feature'] for r in rows('--std=f2003','-L','3:5').values()],
                             ['coarray-spec','coarray-spec','allocate-coarray'])

    def test_image_selectors(self):
        source = """program p
integer :: a(10,10)[*], x[*], i, j, s, y, lo(2), hi(2)
x[i,stat=s] = a(j,1)[i, team_number=2]
y = a(@lo)
y = a(@lo:hi:2)
x[i,notify=n] = 1
y = obj%a(1,2)[f(i,j),k,team=t]%value
y = a(1,:)[i]
x = 1
y = x[i]
y = x
y = sum([1,2])
"""
        bad = ['x[]', 'x[1,]', 'x[,2]', 'x[stat=s]', 'x[i,foo=j]', 'x[i,stat=s,j]',
               'x[1,stat=s,STAT=t]', 'x[1,team=t,team_number=2]', 'x[1,stat=1]',
               'x[1:2]', 'x[i][j]', 'x[i](j)', 'x[i](1:3:2)', 'a(@)', 'a(@:)', 'a(@lo:hi:)']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'images.f90')
            path.write_text(source + ''.join('y = ' + x + '\n' for x in bad) + 'end\n')
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--json', path]

            def rows(*args):
                return list(map(json.loads, subprocess.check_output([*cmd, *args]).splitlines()))

            data = rows('--access')
            self.assertEqual([e['parse'] for r in data[12:-1] for e in r['expressions'] if e['role']=='rhs'],
                             ['unsupported']*len(bad))
            self.assertEqual([r['role'] for r in rows('--expressions', '-L', '3')[0]['expressions']],
                             ['cosubscript', 'stat', 'rhs'])
            def rhs(line):
                return data[line-1]['expressions'][-1]['tree']
            self.assertEqual([n['rule'] for n in rhs(7)['nodes'] if n['kind'] in ('image_selector','team')],
                             [926, 928])
            self.assertEqual([n['slot'] for n in rhs(5)['nodes'] if 'slot' in n], ['lower', 'upper', 'stride'])
            self.assertEqual(rhs(8)['nodes'][rhs(8)['root']-1]['type']['rank'], 1)
            deps = rows('--dependencies')
            self.assertEqual([(x['name'], x['access']) for x in deps[2]['accesses']],
                             [('x','write'), ('i','read'), ('s','write'), ('a','read'), ('j','read'), ('i','read')])
            self.assertEqual([d['kind'] for d in deps[2]['dependencies']], ['selector','value','selector','selector'])
            self.assertTrue(all(d['to']==deps[2]['accesses'][0]['token'] for d in deps[2]['dependencies']))
            self.assertNotIn('previous_write', deps[10]['accesses'][-1])
            self.assertEqual([f['feature'] for f in rows('--std=f2008', '-L', '3')],
                             ['image-stat','image-team-number'])
            self.assertEqual([f['feature'] for f in rows('--std=f2018')],
                             ['multiple-subscript','multiple-subscript','image-notify'])
            self.assertEqual(len(rows('--disable-feature=image-selector')), 6)

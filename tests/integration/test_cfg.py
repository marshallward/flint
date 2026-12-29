import json
from itertools import product
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
class CFGTests(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)

    def cfg(self, name, *args, status=0):
        result = subprocess.run([os.environ['FLINT_NATIVE'], 'cfg', name, *args, '.'],
                                cwd=self.root, capture_output=True, text=True)
        self.assertEqual(result.returncode, status, result.stderr)
        if status:
            self.assertEqual(result.stdout, '')
            return result.stderr
        return result.stdout

    def graph(self, source, name='run', *options):
        (self.root / 'app.F90').write_text(source)
        g = json.loads(self.cfg(name, '--json', *options))
        blocks = {b['id']: b for b in g['blocks']}
        self.assertEqual(len(blocks), len(g['blocks']))
        self.edges = []
        for e in g['edges']:
            start, end = blocks[e['from']], blocks[e['to']]
            # Use the last action in the source and the first in the target.
            def action(block, index):
                if block['kind'] != 'block':
                    return block['kind']
                item = block['statements'][index]
                return f"{item['line']}:{item['kind']}"
            self.edges.append((action(start, -1), e['kind'], action(end, 0)))
        return g

    def test_if_else_and_early_return(self):
        self.graph('''subroutine run(x)
integer x
if (x<0) then
  x=-x
else if (x==0) then
  return
else
  x=x+1
end if
if (x>10) return
x=x*2
end
''')
        self.assertCountEqual(self.edges, [
            ('entry', 'entry', '3:if'), ('3:if', 'true', '4:assignment'),
            ('3:if', 'false', '5:branch'), ('4:assignment', 'next', '9:end-construct'),
            ('5:branch', 'true', '6:return'), ('5:branch', 'false', '7:branch'),
            ('6:return', 'return', 'exit'), ('8:assignment', 'next', '9:end-construct'),
            ('10:if-stmt', 'true', '10:return'), ('10:if-stmt', 'false', '11:assignment'),
            ('10:return', 'return', 'exit'), ('11:assignment', 'next', 'exit')])

    def test_named_transfers_and_loop_back_edges(self):
        self.graph('''subroutine run(n)
outer: do i=1,n
  do
    if (i==1) cycle outer
    if (i==2) exit outer
    exit
  end do
end do outer
return
end
''')
        for edge in [('2:do', 'body', '3:do'), ('2:do', 'done', '9:return'),
                     ('4:cycle', 'cycle', '2:do'), ('5:exit', 'exit', '9:return'),
                     ('6:exit', 'exit', '8:end-construct'), ('7:end-construct', 'back', '3:do'),
                     ('8:end-construct', 'back', '2:do')]:
            self.assertIn(edge, self.edges)
        self.assertFalse(any(a == '3:do' and k == 'done' for a, k, _ in self.edges))

    def test_selection_and_empty_arms(self):
        self.graph('''subroutine run(i)
select case(i)
case default
  stop
case(1,2)
case(3)
  i=0
end select
select case(i)
case(4)
  return
end select
end
''')
        for edge in [('2:select', 'default', '3:guard'), ('2:select', 'case', '5:guard'),
                     ('2:select', 'case', '6:guard'), ('4:stop', 'stop', 'exit'),
                     ('5:guard', 'next', '8:end-construct'), ('7:assignment', 'next', '8:end-construct'),
                     ('9:select', 'no-match', '12:end-construct')]:
            self.assertIn(edge, self.edges)
        self.assertEqual(sum(k == 'no-match' for _, k, _ in self.edges), 1)

    def test_labels_and_unresolved(self):
        self.graph('''subroutine run(i)
if (i) 10,20,30
10 go to (20,30),i
20 go to 999
30 read(*,*,end=040,err=20) i
call check(*20)
40 return
end
''')
        for edge in [('2:arithmetic-if', 'negative', '3:goto'), ('2:arithmetic-if', 'zero', '4:goto'),
                     ('2:arithmetic-if', 'positive', '5:read'), ('3:goto', 'computed', '5:read'),
                     ('3:goto', 'out-of-range', '4:goto'), ('4:goto', 'goto', 'unresolved'),
                     ('5:read', 'end', '7:return'), ('5:read', 'err', '4:goto'),
                     ('6:call', 'alternate', '4:goto')]:
            self.assertIn(edge, self.edges)

    def test_selection_includes_and_rendering(self):
        (self.root / 'body.inc').write_text('print *, \'say "hi"\'\n')
        source = '''module m
interface
  subroutine run()
  end subroutine
end interface
contains
subroutine outer()
contains
subroutine run()
#ifdef ENABLE
include 'body.inc'
#endif
end
end
end module
'''
        self.graph(source, 'm::outer')
        self.assertEqual(self.edges, [('entry', 'entry', 'exit')])
        g = self.graph(source, 'RUN', '-DENABLE')
        self.assertEqual(g['name'], 'm::outer::run')
        item, = g['blocks'][1]['statements']
        self.assertEqual((Path(item['path']).name, item['line']), ('body.inc', 1))
        self.assertIn('say "hi"', self.cfg('run', '-DENABLE'))
        dot = self.cfg('run', '-DENABLE', '--dot')
        self.assertIn('B1 -> B2', dot)
        if shutil.which('dot'):
            subprocess.run(['dot', '-Tsvg'], input=dot, text=True, check=True, stdout=subprocess.DEVNULL)
        (self.root / 'other.f90').write_text('subroutine run()\nend\n')
        self.assertIn('ambiguous procedure', self.cfg('run', status=2))
        self.assertIn('m::outer::run', self.cfg('M::OUTER::RUN'))
        self.assertIn('no matching definition', self.cfg('missing', status=1))
        for flags in [('--dot', '--json'), ('--json', '--dot'), ('--make',)]:
            self.cfg('run', *flags, status=2)

    def test_headerless_main_and_masks(self):
        g = self.graph('integer a(2)\nwhere(a>0)\na=1\nelsewhere\na=2\nend where\nend\n', '<main>')
        self.assertEqual(len(g['blocks']), 3)
        self.assertEqual(len(g['blocks'][1]['statements']), 5)

    def test_shared_loop_terminal(self):
        self.graph('''subroutine run(n)
do 100 i=1,n
do 100 j=1,n
100 continue
end
''')
        self.assertCountEqual(self.edges, [
            ('entry', 'entry', '2:do'), ('2:do', 'body', '3:do'), ('2:do', 'done', 'exit'),
            ('3:do', 'body', '4:continue'), ('3:do', 'done', '2:do'), ('4:continue', 'back', '3:do')])

    def test_label_target_splits_a_straight_run(self):
        self.graph('''subroutine run(i)
if (i<0) go to 20
i=i+1
20 i=i*2
go to 30
i=99
30 end
''')
        self.assertIn(('2:goto', 'goto', '4:assignment'), self.edges)
        self.assertIn(('3:assignment', 'next', '4:assignment'), self.edges)
        self.assertIn(('5:goto', 'goto', 'exit'), self.edges)
        self.assertFalse(any(b == '6:assignment' for _, _, b in self.edges))
        self.assertIn(('6:assignment', 'next', 'exit'), self.edges)

    def test_disconnected_loop_and_alternate_entry(self):
        g = self.graph('''subroutine run(i)
integer i
return
do while (i>0)
  i=i-1
end do
entry reset(i)
i=0
end
''')
        reached = {s['line']: b['reachable'] for b in g['blocks'] for s in b['statements']}
        self.assertEqual(reached, {3: True, 4: False, 5: False, 6: False, 7: True, 8: True})
        self.assertIn('[unreachable]', self.cfg('run'))
        self.assertIn('mistyrose', self.cfg('run', '--dot'))
        self.assertEqual([f['line'] for f in json.loads(self.cfg('run', '--unreachable', '--json'))], [4, 5])

    def test_unknown_targets_only_matter_when_reached(self):
        g = self.graph('subroutine run\n  go to 900\n  print *,42\nend\n')
        self.assertIsNone(g['blocks'][2]['reachable'])
        self.assertTrue(g['blocks'][-1]['reachable'])
        result = subprocess.run([os.environ['FLINT_NATIVE'], 'cfg', '--unreachable', '--json', '.'],
                                cwd=self.root, capture_output=True, text=True, check=True)
        self.assertIn('reachability incomplete', result.stderr)
        self.assertEqual(json.loads(result.stdout), [])
        g = self.graph('subroutine run\n  return\n  go to 900\n  print *,42\nend\n')
        self.assertFalse(g['blocks'][-1]['reachable'])
        self.assertEqual([f['line'] for f in json.loads(self.cfg('--unreachable', '--json'))], [3, 4])

    def test_unreachable_scan_skips_joins_and_reports_included_code(self):
        (self.root / 'tail.inc').write_text('! unreachable\ncall lost()\ncall also_lost()\n')
        self.graph('''subroutine run(i)
if (i>0) then
  return
else
  error stop
end if
include 'tail.inc'
end
subroutine loop()
do
  cycle
end do
end
''')
        (self.root / 'more.f90').write_text('program other\nstop\ncall failed()\nend\n')
        first, second = json.loads(self.cfg('--unreachable', '--json'))
        self.assertEqual((first['name'], Path(first['path']).name, first['line']), ('run', 'tail.inc', 2))
        self.assertEqual((second['name'], second['line']), ('other', 3))
        self.assertIn('unreachable code in run', self.cfg('run', '--unreachable'))
        self.assertEqual(self.cfg('loop', '--unreachable'), '')
        self.cfg('--unreachable', '--dot', status=2)

    def test_possible_branch_and_jump_to_label(self):
        self.graph('''subroutine run()
if (.false.) return
go to 20
call skipped()
20 call reached()
end
''')
        row, = json.loads(self.cfg('--unreachable', '--json'))
        self.assertEqual((row['line'], row['text']), (4, 'call skipped ( )'))

    def reaching(self, source):
        (self.root / 'app.F90').write_text(source)
        return json.loads(self.cfg('run', '--reaching', '--json'))

    def test_data_dependencies(self):
        (self.root / 'app.F90').write_text('''subroutine run(n,y)
integer n,x,y,i
x=1
if (n>0) x=2
do i=1,n
  x=x+1
end do
y=x+x
return
y=x
end
''')
        graph = json.loads(self.cfg('run', '--data-deps', '--json'))
        nodes = {n['id']: n for n in graph['nodes']}
        self.assertEqual(len(nodes), len(graph['nodes']))
        self.assertNotIn(10, [n['line'] for n in nodes.values()])
        self.assertEqual([n['kind'] for n in nodes.values() if n['line'] == 4],
                         ['if-stmt', 'assignment'])
        edges = [e for e in graph['edges'] if e['kind'] == 'RAW']
        waw = [(nodes[e['from']]['line'], nodes[e['to']]['line'])
               for e in graph['edges'] if e['kind'] == 'WAW' and e['variable'] == 'x']
        self.assertCountEqual(waw, [(3, 4), (3, 6), (4, 6), (6, 6)])
        self.assertFalse(any(e['unknown'] for e in edges))
        self.assertEqual([(nodes[e['from']]['kind'], nodes[e['to']]['kind'])
                          for e in edges if e['variable'] == 'n'], [('entry', 'if-stmt'), ('entry', 'do')])
        x = [e for e in edges if e['variable'] == 'x']
        self.assertEqual(len({e['declaration_token'] for e in x}), 1)
        self.assertEqual(sum(e['from'] == e['to'] for e in x), 1)
        self.assertEqual(len({e['read_token'] for e in x}), 3)
        for token in {e['read_token'] for e in x}:
            self.assertEqual([nodes[e['from']]['line'] for e in x if e['read_token'] == token], [3, 4, 6])
        self.assertEqual([nodes[e['to']]['line'] for e in x], [6] * 3 + [8] * 6)
        for option in ('--reaching', '--unreachable', '--dominators', '--loops', '--data-deps'):
            self.cfg('run', '--data-deps', option, status=2)

    def array_graph(self, source):
        (self.root / 'app.F90').write_text(source)
        graph = json.loads(self.cfg('run', '--data-deps', '--json'))
        nodes = {n['id']: n for n in graph['nodes']}
        edges = [e for e in graph['edges'] if 'distance' in e]
        for e in edges:
            for end in ('from', 'to'):
                self.assertTrue(nodes[e[end]]['array_access'])
            if e['kind'] == 'WAW' and e['from'] == e['to']:
                self.assertEqual(e['source_token'], e['target_token'])
                self.assertIn(1, e['distance'])
            else:
                self.assertNotEqual(e['source_token'], e['target_token'])
        return nodes, edges

    def test_array_dependencies(self):
        nodes, edges = self.array_graph('''subroutine run(n)
integer n,i,a(n),b(n),c(n),d(n)
do i=2,n-1
  a(i)=1
  b(i)=a(i)+a(i)
  a(i)=2
  c(i)=c(i-1)
  d(i)=d(i+1)
end do
end
''')
        self.assertCountEqual([(e['kind'], nodes[e['from']]['line'], nodes[e['to']]['line'], e['distance'][0])
                               for e in edges], [('RAW', 4, 5, 0)] * 2 + [('WAR', 5, 6, 0)] * 2 +
                              [('WAW', 4, 6, 0), ('RAW', 7, 7, 1), ('WAR', 8, 8, 1)])
        self.assertTrue(all(e['indices'] == ['i'] and not e['unknown'] for e in edges))
        self.assertEqual(len({e['read_token'] for e in edges if e['kind'] == 'RAW'}), 3)
        self.assertIn('RAW c distance [1]', self.cfg('run', '--data-deps'))
        self.assertIn('label="WAR d distance [1]"', self.cfg('run', '--data-deps', '--dot'))

    def test_array_paths(self):
        nodes, edges = self.array_graph('''subroutine run(p,a)
integer i,a(12),x
logical p
do i=2,10
  a(i)=0
  if (p) then
    a(i)=1
  else
    x=a(i)
  end if
  x=a(i)
  a(i)=2
  x=a(i)
  exit
end do
end
''')
        self.assertCountEqual([(nodes[e['from']]['line'], nodes[e['to']]['line'])
                               for e in edges if e['kind'] == 'RAW'], [(5, 9), (5, 11), (7, 11), (12, 13)])
        self.assertCountEqual([(nodes[e['from']]['line'], nodes[e['to']]['line'])
                               for e in edges if e['kind'] == 'WAW'], [(5, 7), (5, 12), (7, 12)])

    def test_array_nests_and_uncertainty(self):
        nodes, edges = self.array_graph('''subroutine run()
integer i,j,a(12,12),b(12),c(12),d(12),e(12),f(12)
do j=2,10
  do i=10,2,-2
    a(i,j)=a(i+2,j)
    b(i)=b(i)+1
  end do
end do
do concurrent(i=2:10)
  c(i)=c(i-1)
  d(i)=1
  e(i)=d(i)
end do
do i=2,10,2
  f(i)=f(i-1)
end do
end
''')
        self.assertCountEqual([(e['kind'], e['variable'], e['indices'], e['distance']) for e in edges],
                              [('RAW', 'a', ['j', 'i'], [0, 1]), ('RAW', 'd', ['i'], [0]),
                               ('RAW', 'b', ['j', 'i'], [1, 0]), ('WAW', 'b', ['j', 'i'], [1, 0])])
        self.assertEqual({n['line'] for n in nodes.values() if n.get('array_unknown')}, {10})

    def test_repeated_element_distance(self):
        source = '''subroutine run()
integer i,j,k,lo,a(12,12),b(12,12,12)
lo=2
do j=1,12
  do k=12,2,-2
    do i=lo-1,11
      a(i+1,j)=a(i+1,j)+b(i,j,k)
    end do
  end do
end do
end
'''
        outer, middle, inner = self.vectorize(source)
        self.assertFalse(outer['carried'] or inner['carried'])
        self.assertEqual(middle['priority'], 'dependency')
        self.assertIn('reductions', middle['recommendation'])
        self.assertCountEqual([(e['kind'], e['variable'], e['distance'], e['unknown']) for e in middle['carried']],
                              [('RAW', 'a', [0, 1, 0], True), ('WAW', 'a', [0, 1, 0], True)])
        self.assertIn('a: candidate sum reduction (integer, array element)', self.cfg('run', '--vectorize'))
        self.assertEqual([r['operation'] for r in middle['reductions']], ['sum'])
        self.assertFalse(outer['reductions'] or inner['reductions'])
        self.assertIn('RAW a distance [0,1,0]', self.cfg('run', '--data-deps', '--dot'))
        _, store, _ = self.vectorize(source.replace('a(i+1,j)+', ''))
        self.assertEqual([e['kind'] for e in store['carried']], ['WAW'])
        self.assertNotIn('reduction', store['recommendation'])
        for bounds in ('2,2', '3,2'):
            _, once, _ = self.loop_deps(source.replace('12,2,-2', bounds))
            self.assertFalse(once['carried'])
            self.assertNotIn('array-distance-unknown', {i.get('cause') for i in once['issues']})

    def test_repeated_element_limits(self):
        source = '''subroutine run()
integer i,j,k,n,a(12,12)
n=1
do j=1,12
  do k=1,12
    do i=n,12
      a(i,j)=a(i,j)+k
    end do
  end do
end do
end
'''
        for changed in (source.replace('i=n', 'i=k'), source.replace('i=n', 'i=n+k'),
                        source.replace('do i=n', 'n=k\n    do i=n'),
                        source.replace('a(i,j)', 'a(i,1)'), source.replace('k=1,12', 'k=1,12,n')):
            with self.subTest(source=changed):
                _, middle, _ = self.loop_deps(changed)
                self.assertFalse([e for e in middle['carried'] if e['variable'] == 'a'])
                self.assertIn('array-distance-unknown', {i.get('cause') for i in middle['issues']})

    def test_shift_with_invariant_inner_start(self):
        source = '''subroutine run()
integer i,j,lo,a(12,12)
lo=1
do j=2,12
  do i=lo,12
    a(i,j)=a(i,j-1)
  end do
end do
end
'''
        outer, inner = self.vectorize(source)
        self.assertEqual([(e['kind'], e['distance']) for e in outer['carried']], [('RAW', [1, 0])])
        self.assertNotIn('reduction', outer['recommendation'])
        self.assertFalse(inner['carried'])
        outer, _ = self.loop_deps(source.replace('i=lo', 'i=j'))
        self.assertIn('array-distance-unknown', {i.get('cause') for i in outer['issues']})

    def test_unresolved_array_writes(self):
        nodes, edges = self.array_graph('''subroutine run(a,b,k)
integer a(20),b(20),k,i
integer,pointer::p(:)
do i=2,10
  a(i)=0
  a(k)=1
  b(i)=a(i)
  p(i)=p(i-1)
end do
end
''')
        self.assertEqual({n['line'] for n in nodes.values() if n.get('array_unknown')}, {6, 8})
        self.assertEqual([(e['variable'], e['kind'], e['unknown']) for e in edges], [('a', 'RAW', True)])

    def test_array_issue_causes(self):
        loop, = self.loop_deps('''subroutine run(k)
integer k,i,a(12),b(12)
integer,target::t(12)
integer,pointer::p(:)
p=>t
do concurrent(i=2:12)
  a(i)=p(i-1)+t(i)+b(k)
end do
end
''')
        self.assertEqual(loop['status'], 'unknown')
        details = [i for i in loop['issues'] if i['reason'] == 'array-unknown']
        self.assertCountEqual([(i['variable'], i['cause']) for i in details],
                              [('p', 'array-pointer'), ('t', 'array-target'), ('b', 'array-subscript-unknown')])
        graph = json.loads(self.cfg('run', '--data-deps', '--json'))
        node = next(n for n in graph['nodes'] if n['line'] == 7)
        self.assertTrue(node['array_unknown'])
        self.assertEqual(node['array_issues'], [{k: i[k] for k in ('cause', 'variable', 'token')} for i in details])
        self.assertIn('array-target t', self.cfg('run', '--loop-deps'))
        self.assertIn('array-pointer p', self.cfg('run', '--data-deps', '--dot'))

    def test_array_call_arguments(self):
        loop, = self.loop_deps('''subroutine run()
integer i,a(12),b(12)
do concurrent(i=1:12)
  call copy(a(i), b(i))
end do
contains
pure subroutine copy(x,y)
integer,intent(in)::x
integer,intent(out)::y
y=x
end subroutine
end
''')
        self.assertEqual(loop['status'], 'unknown')
        self.assertEqual({i['variable'] for i in loop['issues'] if i.get('cause') == 'array-call-argument'}, {'a', 'b'})

    def test_target_actual_and_ordinary_dummy(self):
        loop, = self.loop_deps('''program caller
integer,target::t(12)
call run(t)
contains
subroutine run(x)
integer,intent(inout)::x(12)
integer i
do concurrent(i=1:12)
  x(i)=x(i)+1
end do
end subroutine
end program
''')
        self.assertEqual(loop['status'], 'none-detected')

    def test_nested_concurrent_conflicts(self):
        for rhs, expected in [('a(i-1,j)', [False, True]), ('a(i-1,j)+a(i,j-1)', [True, True])]:
            with self.subTest(rhs=rhs):
                loops = self.loop_deps(f'''subroutine run()
integer i,j,a(12,12)
do concurrent(j=2:12)
  do concurrent(i=2:12)
    a(i,j)={rhs}
  end do
end do
end
''')
                self.assertEqual([l['status'] for l in loops], ['unknown' if c else 'none-detected' for c in expected])
                for loop, conflict in zip(loops, expected):
                    self.assertEqual({(i['reason'], i['variable']) for i in loop['issues']},
                                     {('unordered-conflict', 'a')} if conflict else set())

    def test_concurrent_conflicts_by_enumeration(self):
        # Compare actual element addresses for each pair of iterations.
        # These inputs exercise the analyzer; conflicts violate DO CONCURRENT.
        declarations = ['subroutine run()', 'integer i,j']
        body, expected = [], []
        strides = [range(3, 8), range(3, 8, 2), range(7, 2, -2)]
        cases = product(strides, strides, range(-2, 3), range(-2, 3))
        for n, (rows, cols, dj, di) in enumerate(cases):
            declarations.append(f'integer a{n}(10,10)')
            body.extend([f'do concurrent(j={rows[0]}:{rows[-1]}:{rows.step})',
                         f'do concurrent(i={cols[0]}:{cols[-1]}:{cols.step})',
                         f'a{n}(i,j)=a{n}(i{di:+d},j{dj:+d})', 'end do', 'end do'])
            iterations = list(product(rows, cols))
            conflicts = set()
            for (j, i), (y, x) in product(iterations, repeat=2):
                if (j, i) != (y, x) and (j, i) == (y + dj, x + di):
                    conflicts.add('j' if j != y else 'i')
            expected.extend(axis in conflicts for axis in ('j', 'i'))
        loops = self.loop_deps('\n'.join(declarations + body + ['end', '']))
        self.assertEqual(len(loops), len(expected))
        for loop, conflict in zip(loops, expected):
            self.assertEqual(loop['status'], 'unknown' if conflict else 'none-detected', loop['line'])
            self.assertEqual({i['reason'] for i in loop['issues']},
                             {'unordered-conflict'} if conflict else set(), loop['line'])

    def test_array_carried_paths(self):
        nodes, edges = self.array_graph('''subroutine run()
integer i,a(12),b(12),c(12)
do i=2,10
  a(i)=0
  a(i)=a(i-1)
  b(i)=1
  b(i+1)=2
end do
do i=2,10
  c(i)=c(i-1)
  exit
end do
end
''')
        self.assertCountEqual([(e['kind'], nodes[e['from']]['line'], nodes[e['to']]['line'], e['distance'])
                               for e in edges], [('WAW', 4, 5, [0]), ('RAW', 5, 5, [1]), ('WAW', 7, 6, [1])])

    def test_write_order_across_branches_and_overwrites(self):
        (self.root / 'app.F90').write_text('''subroutine run(p,y)
logical p
integer x,y
x=1
if (p) then
  y=x+x
else
  x=2
end if
x=3
x=4
end
''')
        graph = json.loads(self.cfg('run', '--data-deps', '--json'))
        lines = {n['id']: n['line'] for n in graph['nodes']}
        edges = [e for e in graph['edges'] if e['variable'] == 'x']
        self.assertCountEqual([(e['kind'], lines[e['from']], lines[e['to']]) for e in edges],
                              [('RAW', 4, 6)] * 2 + [('WAR', 6, 10)] * 2 +
                              [('WAW', 4, 8), ('WAW', 4, 10), ('WAW', 8, 10), ('WAW', 10, 11)])
        for e in edges:
            self.assertEqual('read_token' in e, e['kind'] != 'WAW')
            self.assertEqual('write_token' in e, e['kind'] != 'RAW')
            self.assertFalse(e['unknown'])
        self.assertEqual({e['read_token'] for e in edges if e['kind'] == 'WAR'},
                         {e['read_token'] for e in edges if e['kind'] == 'RAW'})
        self.assertIn('WAR x', self.cfg('run', '--data-deps'))
        self.assertIn('label="WAW x"', self.cfg('run', '--data-deps', '--dot'))

    def test_loop_carried_write_after_read(self):
        (self.root / 'app.F90').write_text('''subroutine run(n,y)
integer i,n,x,y
do i=1,n
  x=i
  y=x
end do
end
''')
        graph = json.loads(self.cfg('run', '--data-deps', '--json'))
        lines = {n['id']: n['line'] for n in graph['nodes']}
        self.assertCountEqual([(e['kind'], lines[e['from']], lines[e['to']])
                               for e in graph['edges'] if e['variable'] == 'x'],
                              [('RAW', 4, 5), ('WAR', 5, 4), ('WAW', 4, 4)])

    def test_data_dependencies_incomplete_effects(self):
        (self.root / 'init.inc').write_text('x=1\n')
        (self.root / 'app.F90').write_text('''subroutine run(y)
integer x,y
include 'init.inc'
call update(x)
y=x
end
''')
        graph = json.loads(self.cfg('run', '--data-deps', '--json'))
        source, call, target = graph['nodes']
        self.assertEqual(Path(source['path']).name, 'init.inc')
        self.assertTrue(call['barrier'])
        self.assertTrue(target['unknown'])
        edge, = graph['edges']
        self.assertTrue(edge['unknown'])
        self.assertEqual((edge['from'], edge['to']), (source['id'], target['id']))
        self.assertIn('  x [unknown]', self.cfg('run', '--data-deps'))
        dot = self.cfg('run', '--data-deps', '--dot')
        self.assertIn('style=dashed,label="x"', dot)
        if shutil.which('dot'):
            subprocess.run(['dot', '-Tsvg'], input=dot, text=True, capture_output=True, check=True)

    def loop_deps(self, source):
        (self.root / 'app.F90').write_text(source)
        return json.loads(self.cfg('run', '--loop-deps', '--json'))['loops']

    def vectorize(self, source):
        baseline = self.loop_deps(source)
        report = json.loads(self.cfg('run', '--vectorize', '--json'))
        self.assertTrue(report['advisory'])
        loops = report['loops']
        if baseline is None:
            self.assertIsNone(loops)
        else:
            self.assertEqual(len(loops), len(baseline))
            for loop, original in zip(loops, baseline):
                self.assertEqual({k: loop[k] for k in original}, original)
                self.assertTrue(loop['recommendation'])
        return loops

    def test_vectorize_dependencies_and_warnings(self):
        clean, carried, conflict, alias = self.vectorize('''subroutine run(a,b,c,n,p)
integer n,i
real a(n),b(n),c(n)
real,pointer::p(:)
do i=1,n
  a(i)=b(i)+c(i)
end do
do i=2,n
  b(i)=b(i-1)+c(i)
end do
do concurrent(i=2:n)
  c(i)=c(i-1)
end do
do concurrent(i=1:n)
  a(i)=p(i)
end do
end
''')
        self.assertEqual(clean['priority'], 'check-compiler')
        self.assertIsNone(clean['axes'][0]['trips'])
        self.assertEqual(clean['axes'][0]['first_subscript'], 3)
        self.assertEqual(carried['priority'], 'dependency')
        self.assertEqual(carried['carried'][0]['distance'], [1])
        self.assertEqual(conflict['priority'], 'conflict')
        self.assertEqual(alias['priority'], 'unresolved')
        self.assertIn('share storage', alias['recommendation'])
        text = self.cfg('run', '--vectorize')
        self.assertIn('safety and speedup are not proven', text)
        self.assertIn('b may read a value written by an earlier iteration', text)
        self.assertIn('b(i)=b(i-1)+c(i)', text)
        self.assertIn('conflicting concurrent accesses', text)
        self.assertNotIn('IEEE', text)
        strict = self.cfg('run', '--vectorize', '--strict-ieee')
        self.assertEqual(strict.count('IEEE: check'), 1)
        self.assertIn('Candidates with warnings (1)', strict)
        detailed = self.cfg('run', '--vectorize', '--detailed')
        self.assertIn('RAW b distance [1] (read after write)', detailed)
        self.assertIn('IEEE exceptions', detailed)
        self.assertEqual(json.loads(self.cfg('run', '--vectorize', '--candidates', '--json'))['loops'], [clean])
        self.assertEqual(json.loads(self.cfg('run', '--obstacles', '--vectorize', '--json'))['loops'],
                         [carried, conflict, alias])
        self.assertNotIn('RAW b', self.cfg('run', '--vectorize', '--candidates', '--detailed'))

    def test_vectorize_ieee_priorities_preserve_evidence(self):
        loops = self.vectorize('''subroutine run
integer i
real a(12),b(12),x
do concurrent(i=1:12)
  a(i)=max(b(i),0.)
end do
do i=2,12
  b(i)=b(i-1)*2.
end do
call update(x)
do concurrent(i=1:12)
  a(i)=x*2.
end do
end
''')
        strict = json.loads(self.cfg('run', '--strict-ieee', '--vectorize', '--json'))['loops']
        self.assertEqual([l['priority'] for l in loops], ['check-compiler', 'dependency', 'review-warnings'])
        self.assertEqual(strict[0]['priority'], 'review-warnings')
        self.assertEqual(strict[1:], loops[1:])
        self.assertEqual([w['reason'] for w in loops[0]['warnings']], ['ieee-environment'])
        self.assertEqual(strict[0]['warnings'], loops[0]['warnings'])
        self.assertIn('[incoming scalar]', self.cfg('run', '--vectorize', '--candidates'))
        self.assertIn('warning: ieee-environment', self.cfg('run', '--vectorize', '--detailed'))

    def test_vectorize_overview_source_and_limit(self):
        (self.root / 'body.inc').write_text('do i=2,12\na(i)=a(i-1)\nend do\n')
        self.vectorize("subroutine run; integer i,a(12)\ninclude 'body.inc'\n" +
                       "do i = 1,12; a(i)=i; end do\n" * 7 + "end\n")
        overview = self.cfg('run', '--vectorize')
        self.assertIn('body.inc', overview)
        self.assertIn('SIMD candidates (7)', overview)
        self.assertIn('... 2 more', overview)
        self.assertEqual(overview.count('do i = 1,12'), 5)
        self.assertNotIn('; a(i)', overview)
        candidates = self.cfg('run', '--vectorize', '--candidates')
        self.assertEqual(candidates.count('do i = 1,12'), 7)
        self.assertNotIn('body.inc', candidates)
        self.assertNotIn('do i = 1,12', self.cfg('run', '--vectorize', '--obstacles'))

    def test_vectorize_overview_scalar_and_access(self):
        self.vectorize('''subroutine run
integer k,total,a(3,4,5)
total=0
do k=1,5
  total=total+k
end do
do k=1,5
  a(1,1,k)=k
end do
end
''')
        text = self.cfg('run', '--vectorize')
        self.assertIn('total: candidate sum reduction (integer)', text)
        self.assertIn('intermediate integer overflow', text)
        self.assertIn('k varies dimension 3 of a', text)
        self.assertEqual(json.loads(self.cfg('run', '--vectorize', '--candidates', '--json'))['loops'], [])

    def test_scalar_reduction_operations(self):
        loop, = self.vectorize('''subroutine run(a)
integer i,m
real a(10),s,p,lo,hi
complex z
s=0.; p=1.; lo=a(1); hi=a(1); m=1; z=(1.,0.)
do i=1,10
  s=((s)+a(i)*2.)
  p=a(i)*p
  lo=min(lo,a(i))
  hi=MAX(a(i),hi)
  m=max(m,i)
  z=z*cmplx(a(i),1.)
end do
end
''')
        self.assertEqual(loop['priority'], 'dependency')
        results = {r['variable']: r for r in loop['reductions']}
        self.assertEqual({k: r['operation'] for k, r in results.items()},
                         dict(s='sum', p='product', lo='minimum', hi='maximum', m='maximum', z='product'))
        for name, r in results.items():
            self.assertFalse(r['array_element'])
            self.assertTrue(any(e['kind'] == 'RAW' and e['from'] == e['to'] == r['action'] and
                                e['variable'] == name for e in loop['carried']))
        self.assertEqual(results['z']['type'], 'complex')
        self.assertEqual(results['m']['caution'], '')
        for name in ('s', 'p', 'z'):
            self.assertIn('rounding', results[name]['caution'])
        for name in ('lo', 'hi'):
            self.assertIn('NaNs and signed zeros', results[name]['caution'])
        self.assertIn('Reduction candidates: 6', self.cfg('run', '--vectorize'))
        strict = json.loads(self.cfg('run', '--vectorize', '--obstacles', '--strict-ieee', '--json'))
        self.assertEqual(strict['loops'][0]['reductions'], loop['reductions'])
        self.assertIn('hi: candidate maximum reduction (real)', self.cfg('run', '--vectorize', '--detailed'))
        self.assertEqual(json.loads(self.cfg('run', '--vectorize', '--candidates', '--json'))['loops'], [])

    def test_array_reduction_operations(self):
        outer, inner = self.vectorize('''subroutine run(a,b,c,d,x)
integer i,k
real a(10),b(10),c(10),d(10),x(10,10)
do k=1,10
  do i=1,10
    a(i)=min(a(i),x(i,k))
    b(i)=max(x(i,k),b(i))
    c(i)=x(i,k)*c(i)
    d(i)=d(i)*2+x(i,k)
  enddo
enddo
end
''')
        self.assertEqual({r['variable']: r['operation'] for r in outer['reductions']},
                         dict(a='minimum', b='maximum', c='product'))
        self.assertTrue(all(r['array_element'] for r in outer['reductions']))
        self.assertFalse(inner['reductions'])
        self.assertIn('d has a recurrence', self.cfg('run', '--vectorize'))

    def test_general_recurrences_are_not_reductions(self):
        source = '''subroutine run(a)
integer i
real a(10),s
s=0.
do i=1,10
  UPDATE
end do
end
'''
        for update in ('s=s-a(i)', 's=a(i)/s', 's=s+s', 's=s*2+a(i)', 's=abs(s)+a(i)',
                       's=s+a(i); a(i)=s', 's=s+a(i); if (i>4) s=0.', 's=s+1.0d0'):
            with self.subTest(update=update):
                loop, = self.vectorize(source.replace('UPDATE', update))
                self.assertFalse(loop['reductions'])
        loop, = self.vectorize(source.replace('UPDATE', 's=max(s,a(i))').replace('s=0.', 'real,external::max\ns=0.'))
        self.assertFalse(loop['reductions'])

    def test_vectorize_overview_unresolved_groups(self):
        self.vectorize('subroutine run(a); integer i,a(12); integer,pointer::p(:)\n' +
                       'do i=1,12; a(i)=p(i); end do\n' * 6 + 'end\n')
        text = self.cfg('run', '--vectorize')
        self.assertIn('Unresolved (6, one representative issue per loop)', text)
        self.assertIn('6  pointer storage', text)
        self.assertEqual(self.cfg('run', '--vectorize', '--obstacles').count('pointer storage: p'), 6)

    def test_vectorize_subscript_positions(self):
        outer, inner, mixed, multi = self.vectorize('''subroutine run()
integer i,j,a(12,12),b(12,12)
do i=1,12
  do j=1,12
    a(i,j)=b(i,j)
  end do
end do
do i=1,12
  a(i,1)=b(1,i)
end do
do concurrent(j=1:12,i=1:12)
  a(i,j)=b(i,j)
end do
end
''')
        self.assertEqual(outer['priority'], 'outer-loop')
        self.assertTrue(outer['contains_loop'])
        self.assertEqual(inner['priority'], 'review-access')
        self.assertEqual(inner['axes'][0]['later_subscript'], 2)
        self.assertIn(inner['axes'][0]['later_example'], ['a', 'b'])
        self.assertEqual(mixed['axes'][0]['pattern'], 'mixed-dimensions')
        self.assertEqual(multi['priority'], 'check-compiler')
        self.assertEqual([(a['index'], a['pattern']) for a in multi['axes']],
                         [('j', 'later-dimension'), ('i', 'first-unit-step')])

    def test_vectorize_steps_and_trip_counts(self):
        loops = self.vectorize('''subroutine run(k)
integer i,k,a(20)
do i=20,1,-1
  a(i)=i
end do
do i=1,20,2
  a(i)=i
end do
do i=1,1
  a(i)=i
end do
do i=1,0
  a(i)=i
end do
do i=1,20,k
  a(i)=i
end do
end
''')
        self.assertEqual([l['priority'] for l in loops],
                         ['check-compiler', 'review-access', 'no-repetition', 'no-repetition', 'unresolved'])
        self.assertEqual([l['axes'][0]['trips'] for l in loops], [20, 10, 1, 0, None])
        self.assertEqual(loops[1]['axes'][0]['pattern'], 'first-nonunit-step')
        self.assertIsNone(loops[-1]['axes'][0]['step'])

    def test_vectorize_unavailable_and_options(self):
        self.assertEqual(self.vectorize('subroutine run; end'), [])
        self.assertIn('0 loops', self.cfg('run', '--vectorize'))
        for flag in ('--candidates', '--obstacles', '--detailed', '--strict-ieee'):
            self.cfg('run', flag, status=2)
            self.cfg('run', '--vectorize', flag, flag, status=2)
        self.cfg('run', '--vectorize', '--candidates', '--obstacles', status=2)
        self.cfg('run', '--vectorize', '--detailed', '--json', status=2)
        unsupported, = self.vectorize('subroutine run(i); integer i; do while(i>0); i=i-1; end do; end')
        self.assertEqual(unsupported['axes'], [])
        self.assertIn('unsupported-loop', [i['reason'] for i in unsupported['issues']])
        self.vectorize('subroutine run(i); if(i>0) go to 99; end')
        for option in ('--reaching', '--unreachable', '--dominators', '--loops', '--data-deps',
                       '--loop-deps', '--dot', '--vectorize'):
            self.cfg('run', '--vectorize', option, status=2)

    def test_vectorize_linked_component(self):
        (self.root / 'types.f90').write_text('module types; type box; integer a(10); end type; end module')
        loop, = self.vectorize('''subroutine run(b)
use types
type(box) b
integer i
do i=1,10
  b%a(i)=i
end do
end
''')
        self.assertEqual(loop['axes'][0]['pattern'], 'untracked')
        self.assertFalse(loop['axes'][0]['indexed_write'])
        self.assertNotEqual(loop['priority'], 'check-compiler')

    def test_loop_dependency_vectors(self):
        outer, inner = self.loop_deps('''subroutine run()
integer i,j,a(20,20),b(20,20),c(20,20)
do j=2,19
  do i=2,19
    a(i,j)=a(i-1,j)
    b(i,j)=b(i+1,j-1)
    c(i,j)=a(i,j)
  end do
end do
end
''')
        self.assertEqual((outer['line'], inner['line']), (3, 4))
        for loop, variable, distance in [(outer, 'b', [1, -1]), (inner, 'a', [0, 1])]:
            self.assertEqual(loop['status'], 'carried')
            self.assertEqual([(e['kind'], e['variable'], e['distance']) for e in loop['carried']],
                             [('RAW', variable, distance)])
        self.assertIn('RAW b distance [1,-1]', self.cfg('run', '--loop-deps'))

    def test_loop_dependency_siblings(self):
        loops = self.loop_deps('''subroutine run()
integer i,a(12),b(12)
do i=1,12
  a(i)=i
  b(i)=a(i)
end do
do i=2,12
  a(i)=b(i)
end do
return
do i=2,12
  a(i)=a(i-1)
end do
end
''')
        self.assertEqual([x['status'] for x in loops], ['none-detected'] * 2)
        self.assertTrue(all(not x['issues'] and not x['carried'] for x in loops))

    def test_loop_dependency_scalars(self):
        loops = self.loop_deps('''subroutine run()
integer i,j,total,x
total=0
do j=1,10
  x=0
  do i=1,10
    x=x+i
    total=total+i
  end do
end do
do i=1,1
  total=total+1
end do
end
''')
        def raw(loop):
            return {e['variable'] for e in loop['carried'] if e['kind'] == 'RAW'}
        self.assertEqual(raw(loops[0]), {'total'})
        self.assertEqual(raw(loops[1]), {'x', 'total'})
        self.assertEqual(loops[2]['carried'], [])
        self.assertTrue(all(e['distance'] is None for x in loops for e in x['carried']))

    def test_loop_dependency_required_inner_write(self):
        outer, inner = self.loop_deps('''subroutine run()
integer i,j,x,y
do j=1,3
  y=x
  x=0
  do i=1,3
    x=x+1
  end do
end do
end
''')
        raw = [e for e in outer['carried'] if e['kind'] == 'RAW']
        self.assertEqual(len(raw), 1)
        self.assertTrue(raw[0]['source_location'].endswith(':7'))
        self.assertTrue(raw[0]['target_location'].endswith(':4'))
        self.assertEqual(inner['status'], 'carried')

    def test_loop_dependency_uncertainty(self):
        loops = self.loop_deps('''subroutine run(k)
integer k,i,a(20),b(20)
do concurrent(i=2:10)
  a(i)=a(i-1)
end do
do i=2,10
  b(k)=i
end do
do while(k>0)
  call update(k)
end do
end
''')
        self.assertEqual([x['status'] for x in loops], ['unknown'] * 3)
        for loop, reason in zip(loops, ['unordered-conflict', 'array-unknown', 'unsupported-loop']):
            self.assertIn(reason, {i['reason'] for i in loop['issues']})
            self.assertFalse(loop['carried'])

    def test_concurrent_element_dependencies(self):
        loops = self.loop_deps('''subroutine run()
integer i,j,a(12,12),b(12,12),c(12,12)
do concurrent(i=1:12,j=1:12)
  a(i,j)=b(i,j)+i
  c(i,j)=a(i,j)
end do
do concurrent(i=1:12,j=1:12,a(i,j)>0) shared(a)
  a(i,j)=1
end do
do concurrent(i=2:12,j=1:12,abs(a(i-1,j))>0)
  a(i,j)=1
end do
end
''')
        self.assertEqual([x['status'] for x in loops], ['none-detected', 'none-detected', 'unknown'])
        self.assertEqual({i['reason'] for i in loops[2]['issues']}, {'unordered-conflict'})
        graph = json.loads(self.cfg('run', '--data-deps', '--json'))
        self.assertCountEqual([(e['kind'], e['distance']) for e in graph['edges'] if 'distance' in e],
                              [('RAW', [0, 0]), ('WAR', [0, 0])])

    def test_concurrent_index_shadowing(self):
        loops = self.loop_deps('''subroutine run()
integer i,a(12),x
i=10
do concurrent(i=1:i)
  a(i)=abs(i)
end do
x=i
end
''')
        self.assertEqual(loops[0]['status'], 'none-detected')
        graph = json.loads(self.cfg('run', '--data-deps', '--json'))
        lines = {n['id']: n['line'] for n in graph['nodes']}
        self.assertCountEqual([(lines[e['from']], lines[e['to']]) for e in graph['edges']
                               if e['kind'] == 'RAW' and e['variable'] == 'i'], [(3, 4), (3, 7)])

    def test_isolated_pointer_destination(self):
        source = '''subroutine run(p)
integer i,j,a(12,12)
integer,pointer::p(:,:)
a=0
do j=1,12
  do i=1,12
    p(i,j)=a(i,j)
  end do
end do
end
'''
        outer, inner = self.vectorize(source)
        self.assertEqual([outer['priority'], inner['priority']], ['outer-loop', 'review-warnings'])
        for loop in (outer, inner):
            self.assertEqual(loop['issues'], [])
            self.assertEqual([(w['reason'], w['variable']) for w in loop['warnings']], [('pointer-destination', 'p')])
            self.assertTrue(loop['axes'][0]['indexed_write'])
        self.assertIn('array-pointer p', self.cfg('run', '--data-deps'))
        self.assertIn('[pointer destination]', self.cfg('run', '--vectorize', '--candidates'))
        for changed in (source.replace('run(p)', 'run(p,a)'),
                        source.replace('a=0', 'target a\na=0'),
                        source.replace('p(i,j)=a(i,j)', 'p(i,j)=p(i,j)'),
                        source.replace('p(i,j)=a(i,j)', 'p(j,j)=a(i,j)'),
                        source.replace('p(i,j)=a(i,j)', 'p(i,j)=a(i,j); p(i,j)=0'),
                        source.replace('p(i,j)=a(i,j)', 'p(i,j)=a(i,j); call touch(p)')):
            with self.subTest(source=changed):
                _, inner = self.loop_deps(changed)
                self.assertIn('array-pointer', {i.get('cause') for i in inner['issues']})
                self.assertNotIn('pointer-destination', {w['reason'] for w in inner['warnings']})

    def test_pointer_component_destination(self):
        outer, inner = self.vectorize('''subroutine run(d)
type diag
  integer,pointer::field(:,:)
end type
type(diag),pointer::d
integer i,j,a(12,12)
a=1
do j=1,12
  do i=1,12
    d%field(i,j)=a(i,j)
  end do
end do
end
''')
        self.assertEqual(inner['priority'], 'review-warnings')
        self.assertEqual(outer['warnings'][0]['variable'], 'field')

    def test_read_only_alias_inputs(self):
        source = '''subroutine run(p,t)
integer i,a(12)
integer,pointer::p(:)
integer,target::t(12)
do i=2,12
  a(i)=p(i-1)+t(i)
end do
end
'''
        loop, = self.vectorize(source)
        self.assertEqual(loop['priority'], 'review-warnings')
        self.assertEqual(loop['issues'], [])
        self.assertCountEqual([(w['variable'], w['reason'], w['cause']) for w in loop['warnings']],
                              [('p', 'read-only-alias', 'array-pointer'), ('t', 'read-only-alias', 'array-target')])
        self.assertIn('array-pointer p', self.cfg('run', '--data-deps'))
        self.assertIn('read-only-alias', self.cfg('run', '--loop-deps'))
        self.assertIn('[read-only alias]', self.cfg('run', '--vectorize', '--candidates'))
        carried, = self.vectorize(source.replace('p(i-1)+t(i)', 'a(i-1)+p(i)+t(i)'))
        self.assertEqual(carried['priority'], 'dependency')
        self.assertIn('a', {e['variable'] for e in carried['carried']})
        for changed in (source.replace('run(p,t)', 'run(p,t,a)'),
                        source.replace('integer i,a(12)', 'integer i,a(12)\ntarget a'),
                        source.replace('integer i,a(12)', 'integer,target::i\ninteger a(12)'),
                        source.replace('end do', '  if (i==3) t(i)=0\nend do'),
                        source.replace('end do', '  p(i)=0\nend do'),
                        source.replace('end do', '  call change(p)\nend do'),
                        source.replace('end do', '  p=>t\nend do')):
            with self.subTest(source=changed):
                loop, = self.loop_deps(changed)
                self.assertIn('array-pointer', {i.get('cause') for i in loop['issues']})

    def test_read_only_alias_runtime_shape(self):
        loop, = self.loop_deps('''subroutine run(p,g)
type grid
  integer n
end type
type(grid) g
integer i
integer,dimension(g%n)::a
integer,pointer::p(:)
do i=1,g%n
  a(i)=p(i)
end do
end
''')
        self.assertEqual(loop['issues'], [])
        self.assertEqual([w['reason'] for w in loop['warnings']], ['read-only-alias'])

    def test_read_only_alias_is_loop_specific(self):
        outer, inner = self.loop_deps('''subroutine run(p,t)
integer i,j,a(12,12)
integer,pointer::p(:)
integer,target::t(12)
do j=1,12
  do i=1,12
    a(i,j)=p(i)
  end do
  t(j)=0
end do
end
''')
        self.assertIn('array-pointer', {i.get('cause') for i in outer['issues']})
        self.assertEqual(inner['issues'], [])
        self.assertIn('read-only-alias', {w['reason'] for w in inner['warnings']})

    def test_concurrent_alias_and_environment(self):
        loops = self.loop_deps('''subroutine run()
integer i
real a(12),b(12)
real,pointer::p(:)
do concurrent(i=1:12)
  a(i)=b(i)*2.
end do
do concurrent(i=1:12)
  b(i)=p(i)*2.
end do
end
''')
        self.assertEqual([loop['status'] for loop in loops], ['none-detected', 'unknown'])
        self.assertEqual(loops[0]['issues'], [])
        self.assertIn('alias-unknown', {i['reason'] for i in loops[1]['issues']})
        for loop in loops:
            self.assertEqual([w['reason'] for w in loop['warnings']], ['ieee-environment'])
        self.assertIn('warning: ieee-environment', self.cfg('run', '--loop-deps'))

    def test_ieee_mask_and_carried_accesses(self):
        loops = self.loop_deps('''subroutine run()
integer i
real a(12),b(12),c(12)
do concurrent(i=1:12,abs(a(i))>0.)
  a(i)=1./a(i)
end do
do concurrent(i=2:12)
  b(i)=b(i-1)*2.
end do
do i=2,12
  c(i)=c(i-1)*2.
end do
end
''')
        self.assertEqual([x['status'] for x in loops], ['none-detected', 'unknown', 'carried'])
        self.assertEqual([len(x['warnings']) for x in loops], [2, 1, 1])
        self.assertIn('unordered-conflict', {i['reason'] for i in loops[1]['issues']})
        self.assertEqual([(e['variable'], e['distance'], e['unknown']) for e in loops[2]['carried']],
                         [('c', [1], False)])
        graph = json.loads(self.cfg('run', '--data-deps', '--json'))
        self.assertEqual([n['line'] for n in graph['nodes'] if n.get('ieee_environment')], [4, 5, 8, 11])
        self.assertIn('[ieee-environment]', self.cfg('run', '--data-deps', '--dot'))

    def test_ieee_scalar_and_split_if(self):
        loops = self.loop_deps('''subroutine run()
integer i
real x,a(12),b(12)
do concurrent(i=1:12)
  if (abs(a(i))>0.) b(i)=1.
  if (i>2) a(i)=b(i)*2.
end do
do concurrent(i=1:12)
  x=abs(x)+1.
end do
do concurrent(i=1:12)
  call update(a(i)*2.)
end do
end
''')
        self.assertEqual([x['status'] for x in loops], ['none-detected', 'unknown', 'unknown'])
        self.assertIn('unordered-conflict', {i['reason'] for i in loops[1]['issues']})
        self.assertIn('incomplete-effects', {i['reason'] for i in loops[2]['issues']})
        graph = json.loads(self.cfg('run', '--data-deps', '--json'))
        nodes = {n['id']: n for n in graph['nodes']}
        self.assertEqual([nodes[w['action']]['kind'] for w in loops[0]['warnings']], ['if-stmt', 'assignment'])
        self.assertTrue(all(len(loop['warnings']) > 0 for loop in loops))

    def test_counted_incoming_scalar(self):
        source = '''subroutine run(scale)
integer i,x,scale,a(12)
call update(x)
do i=1,12
  a(i)=x
end do
end
'''
        loop, = self.vectorize(source)
        self.assertEqual(loop['priority'], 'review-warnings')
        self.assertEqual([w['reason'] for w in loop['warnings']], ['incoming-scalar'])
        reads = json.loads(self.cfg('run', '--reaching', '--json'))['reads']
        self.assertTrue(next(r for r in reads if r['variable'] == 'x' and r['read']['line'] == 5)['unknown'])
        for rhs in ('x+scale', 'x\n  if (i==1) x=2', 'x\n  call update(x)'):
            with self.subTest(rhs=rhs):
                loop, = self.loop_deps(source.replace('a(i)=x', 'a(i)='+rhs))
                self.assertIn('scalar-unknown', {i['reason'] for i in loop['issues']})

    def test_nested_counted_incoming_bounds(self):
        source = '''subroutine run()
integer i,j,n,x,a(12,12)
call setup(n,x,i)
do j=1,12
  do i=1,n
    a(i,j)=x
  end do
end do
end
'''
        outer, inner = self.vectorize(source)
        self.assertEqual(outer['priority'], 'outer-loop')
        self.assertEqual(inner['priority'], 'review-warnings')
        self.assertEqual([w['reason'] for w in outer['warnings']], ['incoming-scalar'] * 2)
        graph = json.loads(self.cfg('run', '--data-deps', '--json'))
        self.assertTrue(next(n for n in graph['nodes'] if n['line'] == 5)['order_unknown'])
        for bounds in ('i,n', '1,n+i'):
            outer, _ = self.loop_deps(source.replace('1,n', bounds))
            self.assertIn('scalar-unknown', {i['reason'] for i in outer['issues']})
        outer, inner = self.loop_deps(source.replace('end do\nend\n', 'x=2\nend do\nend\n'))
        self.assertIn('scalar-unknown', {i['reason'] for i in outer['issues']})
        self.assertEqual([w['reason'] for w in inner['warnings']], ['incoming-scalar'])

    def test_three_counted_counters(self):
        source = '''subroutine run()
integer i,j,k,n,a(12,12,12)
call setup(n,i,j,k)
do k=1,n
  do j=1,n
    do i=1,n
      a(i,j,k)=i+j+k
    end do
  end do
end do
end
'''
        loops = self.loop_deps(source)
        self.assertTrue(all(not l['issues'] for l in loops))
        for changed in (source.replace('j=1,n', 'j=i,n'), source.replace('do j', 'n=i\n  do j')):
            outer, _, _ = self.loop_deps(changed)
            self.assertIn('scalar-unknown', {i['reason'] for i in outer['issues']})

    def test_nested_private_temporary(self):
        source = '''subroutine run()
integer i,j,t,a(12,12)
do j=1,12
  do i=1,12
    t=i+j
    a(i,j)=t
  end do
end do
end
'''
        for loop in self.vectorize(source):
            self.assertEqual([w['variable'] for w in loop['warnings'] if w['reason']=='private-temporary'], ['t'])
            self.assertIn('WAW', {e['kind'] for e in loop['carried']})
        self.assertIn('t: consider a private copy', self.cfg('run', '--vectorize'))
        for changed in (source.replace('run()', 'run(t)'), source.replace('t=i+j', 't=t+i'),
                        source.replace('t=i+j', 'if(i>2) t=i+j'),
                        source.replace('  do i', '  a(1,j)=t\n  do i'),
                        source.replace('end do\nend\n', 'end do\nprint *,t\nend\n')):
            with self.subTest(source=changed):
                for loop in self.loop_deps(changed):
                    self.assertNotIn('private-temporary', {w['reason'] for w in loop['warnings']})

    def test_concurrent_incoming_scalar(self):
        loops = self.loop_deps('''subroutine run(scale)
integer i
real x,scale,a(12),b(12),c(12)
call update(x)
do concurrent(i=1:12)
  a(i)=x*2.
end do
do concurrent(i=1:12)
  b(i)=x+scale
end do
do concurrent(i=1:12)
  c(i)=x
  if (i==1) call update(x)
end do
end
''')
        self.assertEqual([x['status'] for x in loops], ['none-detected', 'unknown', 'unknown'])
        self.assertEqual({w['reason'] for w in loops[0]['warnings']}, {'incoming-scalar', 'ieee-environment'})
        for loop in loops[1:]:
            self.assertIn('scalar-unknown', {i['reason'] for i in loop['issues']})
            self.assertNotIn('incoming-scalar', {w['reason'] for w in loop['warnings']})
        graph = json.loads(self.cfg('run', '--data-deps', '--json'))
        self.assertTrue(next(n for n in graph['nodes'] if n['line'] == 6)['unknown'])

    def test_concurrent_private_counted_index(self):
        loops = self.loop_deps('''subroutine run()
integer i,j,k,n,x
real a(12,12),b(12,12,12)
k=7
n=12
do concurrent(j=1:12) local(k)
  do k=1,n
    do concurrent(i=1:n)
      a(i,j)=a(i,j)+b(i,j,k)
    end do
  end do
end do
x=k
end
''')
        self.assertEqual([l['status'] for l in loops], ['none-detected', 'unknown', 'none-detected'])
        self.assertIn('array-unknown', {i['reason'] for i in loops[1]['issues']})
        self.assertIn('array-distance-unknown', {i.get('cause') for i in loops[1]['issues']})
        graph = json.loads(self.cfg('run', '--data-deps', '--json'))
        lines = {n['id']: n['line'] for n in graph['nodes']}
        self.assertEqual([(lines[e['from']], lines[e['to']]) for e in graph['edges']
                          if e['variable'] == 'k' and e['kind'] == 'RAW'], [(4, 13)])

    def test_concurrent_partial_distance(self):
        loops = self.loop_deps('''subroutine run()
integer i,j,k,a(12,12)
do concurrent(j=1:12) local(k)
  do k=1,12
    do concurrent(i=2:12)
      a(i,j)=a(i-1,j)
    end do
  end do
end do
end
''')
        self.assertEqual([l['status'] for l in loops], ['none-detected', 'unknown', 'unknown'])
        for loop in loops[1:]:
            self.assertIn('array-unknown', {i['reason'] for i in loop['issues']})

    def test_concurrent_symbolic_inner_bounds(self):
        outer, inner = self.loop_deps('''subroutine run()
integer i,j,k,a(12,12)
do k=1,12
  do concurrent(i=k:12,j=1:12)
    a(i,j)=a(i,j)+k
  end do
end do
end
''')
        self.assertEqual(outer['status'], 'unknown')
        self.assertIn('array-unknown', {i['reason'] for i in outer['issues']})
        self.assertEqual(inner['status'], 'none-detected')

    def test_concurrent_unsupported_private_indices(self):
        for clause in ['local(x)', 'local(k,x)', 'local_init(k)', 'local(k) shared(a)']:
            with self.subTest(clause=clause):
                loops = self.loop_deps(f'''subroutine run()
integer j,k,x,a(12,12)
do concurrent(j=1:12) {clause}
  do k=1,12
    a(k,j)=k
  end do
end do
end
''')
                self.assertEqual(loops[0]['status'], 'unknown')
                self.assertIn('incomplete-effects', {i['reason'] for i in loops[0]['issues']})

    def test_concurrent_unresolved_effects(self):
        loops = self.loop_deps('''subroutine run()
integer i,j,x,a(12),b(12)
do concurrent(i=1:12)
  x=x+a(i)
end do
do concurrent(i=1:12) local(x)
  x=i
  b(i)=x
end do
do concurrent(i=1:12)
  call update(a(i))
end do
do concurrent(i=1:12,j=1:12)
  a(i)=j
end do
end
''')
        self.assertTrue(all(loop['status'] == 'unknown' for loop in loops))
        for loop, reason in zip(loops, ['unordered-conflict', 'incomplete-effects',
                                        'incomplete-effects', 'array-unknown']):
            self.assertIn(reason, {issue['reason'] for issue in loop['issues']})

    def test_loop_dependency_options_and_unavailable(self):
        self.assertEqual(self.loop_deps('subroutine run\nend\n'), [])
        self.assertIsNone(self.loop_deps('subroutine run\ngo to 99\nend\n'))
        for option in ('--reaching', '--unreachable', '--dominators', '--loops', '--data-deps', '--loop-deps', '--dot'):
            self.cfg('run', '--loop-deps', option, status=2)

    def test_data_dependencies_empty_and_unavailable(self):
        path = self.root / 'app.F90'
        for body, expected in [('', []), ('go to 99\n', None)]:
            path.write_text(f'subroutine run\n{body}end\n')
            graph = json.loads(self.cfg('run', '--data-deps', '--json'))
            self.assertEqual((graph['nodes'], graph['edges']), (expected, expected))

    def test_reaching_linked_component_and_call(self):
        (self.root / 'action.inc').write_text('x=3\nb%n=1\n')
        source = '''subroutine run(b,y)
use types, only: box, bump
implicit none
type(box) :: b
integer :: x,y
include 'action.inc'
y=x
call bump(y)
y=x+y
end
'''
        def reads():
            return [r for r in self.reaching(source)['reads'] if r['variable'] == 'x']

        standalone = reads()
        self.assertEqual([r['unknown'] for r in standalone], [True, True])
        provider = self.root / 'types.f90'
        provider.write_text('module other\nend module\n')
        self.assertEqual(reads(), standalone)
        provider.write_text('''module types
type box
  integer :: n
end type
contains
subroutine bump(n)
integer, intent(inout) :: n
n=n+1
end subroutine
end module
''')
        linked = reads()
        self.assertEqual(linked, [dict(standalone[0], unknown=False), standalone[1]])
        definition, = linked[0]['definitions']
        self.assertEqual((Path(definition['path']).name, definition['line']), ('action.inc', 1))

    def test_reaching_linked_subscript_and_imported_object(self):
        (self.root / 'a.f90').write_text('''module types
integer :: shared
type box
  integer :: items(10)
end type
end module
''')
        result = self.reaching('''subroutine run(b,y)
use types, only: box, alias => shared
implicit none
type(box) :: b
integer :: k,y
k=1
y=b%items(k)
y=alias
end
''')
        read, = result['reads']
        self.assertEqual((read['variable'], read['unknown']), ('k', False))
        self.assertEqual([d['line'] for d in read['definitions']], [6])
        graph = json.loads(self.cfg('run', '--data-deps', '--json'))
        edge, = [e for e in graph['edges'] if e['kind'] == 'RAW']
        self.assertEqual((edge['variable'], edge['unknown']), ('k', False))
        self.assertEqual(edge['declaration_token'], read['declaration_token'])

    def test_pure_call_write_limits(self):
        provider = self.root / 'ops.f90'
        source = '''subroutine run(y)
use ops, only: update
implicit none
integer :: x,t,y
x=1
t=2
call update(b=t,a=x)
y=x+t
x=3
end
'''
        for prefix, uncertain in [('pure', False), ('elemental', False),
                                  ('impure elemental', True), ('', True)]:
            with self.subTest(prefix=prefix):
                provider.write_text(f'''module ops
contains
{prefix} subroutine update(a,b)
integer,intent(in) :: a
integer,intent(inout) :: b
b=b+a
end subroutine
end module
''')
                reads = self.reaching(source)['reads']
                self.assertEqual([(r['variable'], r['unknown']) for r in reads], [('x', uncertain), ('t', True)])
                self.assertEqual([[d['line'] for d in r['definitions']] for r in reads], [[5], [6]])
                graph = json.loads(self.cfg('run', '--data-deps', '--json'))
                order = {e['kind']: e['unknown'] for e in graph['edges'] if e['variable'] == 'x'}
                self.assertEqual(order, {'RAW': uncertain, 'WAR': True, 'WAW': uncertain})

    def test_pure_call_out_and_nested_expression(self):
        source = '''module ops
contains
pure subroutine update(a,b)
integer,intent(in) :: a
integer,intent(out) :: b
b=a
end subroutine
subroutine run(y)
integer :: x,t,y
x=1
t=2
call update(x,t)
y=x+t
end subroutine
end module
'''
        reads = self.reaching(source)['reads']
        self.assertEqual([r['unknown'] for r in reads], [False, True])
        self.assertEqual([d['line'] for d in reads[1]['definitions']], [11])
        nested = self.reaching(source.replace('update(x,t)', 'update(int(f(x)),t)'))
        self.assertEqual([r['unknown'] for r in nested['reads'] if r['read']['line'] == 13], [True, True])

    def test_pure_function_and_mixed_calls(self):
        source = '''module ops
contains
pure integer function f(a)
integer,intent(in) :: a
f=a+1
end function
integer function g(a)
integer,intent(in) :: a
g=a
end function
subroutine run(y)
integer x,y
x=1
y=f(1)+f(2)
y=x
end subroutine
end module
'''
        for expr, uncertain in [('f(1)+f(2)', False), ('g(1)+f(2)', True), ('f(1)+g(2)', True)]:
            with self.subTest(expr=expr):
                read, = self.reaching(source.replace('f(1)+f(2)', expr))['reads']
                self.assertEqual((read['variable'], read['unknown']), ('x', uncertain))

    def test_reaching_joins_and_overwrites(self):
        result = self.reaching('''subroutine run(n,y)
integer n,x,y
if (n>0) x=1
y=x
if (n<0) then
  x=2
else
  x=3
end if
y=x
x=4
y=x
return
y=x
end
''')
        reads = [r for r in result['reads'] if r['variable'] == 'x']
        self.assertEqual([(r['read']['line'], r['entry'], [d['line'] for d in r['definitions']])
                          for r in reads], [(4, True, [3]), (10, False, [6, 8]), (12, False, [11])])
        self.assertFalse(any(r['unknown'] for r in reads))
        self.assertIn('10  x <- 6, 8', self.cfg('run', '--reaching'))
        for option in ('--dot', '--loops', '--dominators', '--unreachable'):
            self.cfg('run', '--reaching', option, status=2)

    def test_reaching_independent_array_and_component_writes(self):
        result = self.reaching('''subroutine run(a,y)
integer a(4), y, i, x
type pair
  integer value
end type
type(pair) p
x=7
do i=1,4
  a(i)=x
end do
p%value=x
a(:)=0
y=x
end
''')
        reads = [r for r in result['reads'] if r['variable'] == 'x']
        self.assertEqual([r['read']['line'] for r in reads], [9, 11, 13])
        for read in reads:
            self.assertFalse(read['unknown'])
            self.assertFalse(read['entry'])
            self.assertEqual([d['line'] for d in read['definitions']], [7])
        self.assertEqual([b['line'] for b in result['barriers']], [9, 11, 12])

    def test_reaching_partial_write_is_specific_to_each_read(self):
        result = self.reaching('''subroutine run(a,b,y)
integer a(2), b, x, y
x=1
a(1)=0
y=x+b
end
''')
        self.assertEqual({r['variable']: r['unknown'] for r in result['reads']}, {'x': False, 'b': True})
        # A declaration can also be a dummy of an alternate entry.
        result = self.reaching('''subroutine run(a,y)
integer a(2),x,y
return
entry other(a,x,y)
a(1)=2
y=x
end
''')
        read, = result['reads']
        self.assertTrue(read['entry'] and read['unknown'])

    def test_reaching_possible_storage_association(self):
        for declaration, write in [
                ('integer a(2)\\nequivalence (x,a(1))', 'a(1)=2'),
                ('integer a(2)\\ntarget x', 'a(1)=2'),
                ('integer, target :: b(2)\ninteger, pointer :: a(:)\na=>b', 'a(1)=2'),
                ('integer a(2)\\nsave x', 'a(1)=2'),
                ('integer a(2)', 'a(1)=unknown_function()')]:
            with self.subTest(declaration=declaration, write=write):
                result = self.reaching(f'''subroutine run(y)
integer x,y
{declaration}
x=1
{write}
y=x
end
''')
                read, = [r for r in result['reads'] if r['variable'] == 'x']
                self.assertTrue(read['unknown'])

    def test_reaching_same_root_substring(self):
        result = self.reaching('''subroutine run(y)
character(3) x,y
x='abc'
x(1:1)='d'
y=x
end
''')
        read, = [r for r in result['reads'] if r['variable'] == 'x']
        self.assertTrue(read['unknown'])

    def test_reaching_intrinsic_allocation(self):
        result = self.reaching('''subroutine run(y)
integer y,n
type buffer
  integer, allocatable :: data(:)
end type
type(buffer) buf
integer, allocatable :: a(:)
n=4
allocate(a(n),buf%data(n),source=0)
deallocate(a,buf%data)
a=[n,n]
y=n
end
''')
        reads = [r for r in result['reads'] if r['variable'] == 'n']
        self.assertEqual([r['read']['line'] for r in reads], [9, 9, 11, 11, 12])
        for r in reads:
            self.assertFalse(r['unknown'])
            self.assertEqual([d['line'] for d in r['definitions']], [8])
        self.assertEqual([b['line'] for b in result['barriers']], [9, 10, 11])

    def test_reaching_allocation_with_other_effects(self):
        for action in ['allocate(a(n),stat=i)', 'allocate(a(f(n)))', 'allocate(a(n),source=f(n))',
                       'allocate(a(n),p(n))', 'allocate(a(n),obj)', 'deallocate(obj)']:
            with self.subTest(action=action):
                setup = 'allocate(obj)' if action == 'deallocate(obj)' else ''
                result = self.reaching(f'''subroutine run(y)
integer y,n,i
integer, external :: f
type resource
  integer data
end type
type(resource), allocatable :: obj
integer, allocatable :: a(:)
integer, pointer :: p(:)
{setup}
n=4
{action}
y=n
end
''')
                self.assertEqual(result['reads'][-1]['variable'], 'n')
                self.assertTrue(result['reads'][-1]['unknown'])

    def test_reaching_conditional_transfers(self):
        result = self.reaching('''subroutine run(n,y)
integer n,x,y
x=1
if (n<0) return
y=x
if (x>0) call update(x)
y=x
end
''')
        self.assertEqual([(r['read']['line'], r['unknown']) for r in result['reads']],
                         [(4, False), (5, False), (6, False), (7, True)])
        self.assertEqual([b['line'] for b in result['barriers']], [4, 6])
        result = self.reaching('''subroutine run(n,y)
integer n,y
logical, external :: probe
if (probe(n)) return
y=n
end
''')
        read, = [r for r in result['reads'] if r['read']['line'] == 5]
        self.assertTrue(read['unknown'])
        result = self.reaching('''subroutine run(n,y)
integer n,x,y
x=1
do
  if (n<0) exit
  if (x>0) cycle
  y=x
end do
end
''')
        # The taken CYCLE remains uncertain on a later iteration.
        self.assertEqual([r['unknown'] for r in result['reads']], [True, True, True])
        self.assertEqual([b['line'] for b in result['barriers']], [5, 6])

    def test_reaching_previous_iteration_and_zero_trips(self):
        result = self.reaching('''subroutine run(n,y)
integer n,x,y,i
x=0
do i=1,n
  x=x+i
  n=n-1
end do
y=x
do while (y>0)
  y=y-1
end do
end
''')
        self.assertEqual(result['barriers'], [])
        reads = {(r['read']['line'], r['variable']): [d['line'] for d in r['definitions']] for r in result['reads']}
        self.assertEqual(reads, {(4, 'n'): [], (5, 'x'): [3, 5], (5, 'i'): [4], (6, 'n'): [6],
                                 (8, 'x'): [3, 5], (9, 'y'): [8, 10], (10, 'y'): [8, 10]})

    def test_reaching_gaps_and_includes(self):
        (self.root / 'init.inc').write_text('x=1\n')
        result = self.reaching('''subroutine run(y)
integer x,y
include 'init.inc'
call update(x)
y=x
x=2
y=x
end
''')
        first, second = [r for r in result['reads'] if r['variable'] == 'x']
        self.assertTrue(first['unknown'])
        self.assertEqual(Path(first['definitions'][0]['path']).name, 'init.inc')
        self.assertFalse(second['unknown'])
        self.assertEqual([d['line'] for d in second['definitions']], [6])
        self.assertEqual([b['line'] for b in result['barriers']], [4])
        self.assertIsNone(self.reaching('subroutine run\ngo to 99\nend\n')['reads'])

    def test_multiple_latches(self):
        g = self.graph('''subroutine run(n,a)
real a(n)
do i=1,n
  if (a(i)<0) cycle
  a(i)=sqrt(a(i))
end do
end
''', 'run', '--loops')
        loop, = g['loops']
        self.assertFalse(g['irreducible'])
        self.assertEqual((loop['header'], loop['depth'], loop['parent'], loop['line']), (2, 1, None, 3))
        self.assertEqual(loop['blocks'], [2, 3, 4, 5])
        self.assertEqual(loop['latches'], [4, 5])
        self.assertEqual(loop['exits'], [{'from': 2, 'to': 6, 'kind': 'done'}])
        self.assertIn('Back to B2 from: B4, B5', self.cfg('run', '--loops'))
        dot = self.cfg('run', '--loops', '--dominators', '--dot')
        self.assertIn('[loop depth 1]', dot)
        self.assertIn('idom: B1', dot)
        self.assertEqual(dot.count('color="blue3"'), 2)
        self.assertIn('color="darkorange3"', dot)
        self.assertEqual(json.loads(self.cfg('run', '--json'))['edges'], g['edges'])
        self.cfg('run', '--loops', '--unreachable', status=2)
        self.cfg('--unreachable', '--loops', status=2)

    def test_nested_loop_exits(self):
        g = self.graph('''subroutine run(n)
outer: do i=1,n
  do j=1,n
    if (j==i) cycle outer
    if (j>i) exit
    print *, j
  end do
end do outer
end
''', 'run', '--loops', '--dominators')
        outer, inner = g['loops']
        self.assertEqual((outer['depth'], inner['depth'], inner['parent']), (1, 2, outer['header']))
        self.assertLess(set(inner['blocks']), set(outer['blocks']))
        self.assertEqual(len(outer['latches']), 2)
        self.assertEqual([e['kind'] for e in outer['exits']], ['done'])
        # Both jumps leave the natural loop at the test, before the action.
        self.assertCountEqual([e['kind'] for e in inner['exits']], ['done', 'true', 'true'])
        for loop in g['loops']:
            members = set(loop['blocks'])
            self.assertEqual(loop['exits'], [e for e in g['edges'] if e['from'] in members and e['to'] not in members])

    def test_legacy_and_dead_loops(self):
        g = self.graph('''subroutine run(i)
10 i=i-1
if (i>0) go to 10
return
20 go to 20
end
''', 'run', '--loops')
        loop, = g['loops']
        self.assertEqual(loop['line'], 2)
        self.assertEqual(loop['exits'][0]['kind'], 'false')
        g = self.graph('subroutine run\n10 goto 10\nend\n', 'run', '--loops')
        loop, = g['loops']
        self.assertEqual((loop['blocks'], loop['latches'], loop['exits']), ([2], [2], []))
        g = self.graph('subroutine run\ndo\nexit\nend do\nend\n', 'run', '--loops')
        self.assertEqual(g['loops'], [])
        self.assertFalse(g['irreducible'])

    def test_irreducible_and_unknown_loops(self):
        g = self.graph('''subroutine run(i)
if (i>0) go to 20
10 i=i+1
20 i=i-2
if (i>0) go to 10
end
''', 'run', '--loops')
        self.assertTrue(g['irreducible'])
        self.assertEqual(g['loops'], [])
        g = self.graph('subroutine run\ngo to 99\nend\n', 'run', '--loops')
        self.assertIsNone(g['loops'])
        self.assertIsNone(g['irreducible'])

    def test_diamond_dominators(self):
        g = self.graph('''subroutine run(i)
if (i>0) then
  i=1
else
  i=2
end if
print *,i
end
''', 'run', '--dominators')
        self.assertTrue(g['dominance_complete'])
        self.assertEqual([(b['idom'], b['ipdom']) for b in g['blocks']],
                         [(None, 2), (1, 5), (2, 5), (2, 5), (2, 6), (5, None)])
        self.assertEqual(self.cfg('run', '--dominators').splitlines()[3].split()[:3], ['B2', 'B1', 'B5'])
        self.assertIn('idom: B1   ipdom: B5', self.cfg('run', '--dominators', '--dot'))
        self.assertEqual(g['edges'], json.loads(self.cfg('run', '--json'))['edges'])
        self.cfg('run', '--unreachable', '--dominators', status=2)
        self.cfg('--unreachable', '--dominators', status=2)

    def test_dominance_with_nonterminating_path(self):
        g = self.graph('''subroutine run(i)
if (i>0) then
  do
    cycle
  end do
end if
return
end
''', 'run', '--dominators')
        def at(line):
            return next(b for b in g['blocks'] if any(s['line'] == line for s in b['statements']))
        self.assertEqual(at(2)['ipdom'], at(7)['id'])
        self.assertIsNone(at(3)['ipdom'])
        self.assertEqual(at(4)['idom'], at(3)['id'])
        self.assertIsNone(at(5)['idom'])
        self.assertIsNone(at(5)['ipdom'])

    def test_unresolved_dominance(self):
        g = self.graph('subroutine run(i)\nif(i>0) go to 99\nreturn\nend\n', 'run', '--dominators')
        self.assertFalse(g['dominance_complete'])
        self.assertTrue(all(b['idom'] is None and b['ipdom'] is None for b in g['blocks']))
        g = self.graph('subroutine run\nreturn\ngo to 99\nend\n', 'run', '--dominators')
        self.assertTrue(g['dominance_complete'])
        self.assertEqual(g['blocks'][1]['idom'], 1)

    def test_dominance_against_block_removal(self):
        # Two entrances into a cycle, a shared exit and an early return.
        g = self.graph('''subroutine run(i)
if (i>0) go to 20
10 i=i-1
if (i==0) return
20 i=i+2
if (i<10) go to 10
if (i>30) stop
print *,i
end
''', 'run', '--dominators')
        for key, root, src, dst in [('idom', 'entry', 'from', 'to'), ('ipdom', 'exit', 'to', 'from')]:
            start = next(b['id'] for b in g['blocks'] if b['kind'] == root)

            def visit(skip=None):
                todo = [start] if start != skip else []
                reached = set(todo)
                for node in todo:
                    for e in g['edges']:
                        if e[src] == node and e[dst] != skip and e[dst] not in reached:
                            reached.add(e[dst])
                            todo.append(e[dst])
                return reached

            nodes = visit()
            ancestors = {b: {cut for cut in nodes - {b} if b not in visit(cut)} for b in nodes}
            for block in g['blocks']:
                parents = ancestors[block['id']]
                if not parents:
                    self.assertIsNone(block[key])
                else:
                    self.assertIn(block[key], parents)
                    self.assertEqual(ancestors[block[key]], parents - {block[key]})

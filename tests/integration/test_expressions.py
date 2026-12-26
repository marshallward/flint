import json
import os
import subprocess
import tempfile
from pathlib import Path
import unittest


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
class ExpressionsTests(unittest.TestCase):
    def test_recognition_before_expression_analysis(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'actions.F90')
            path.write_text('''#define RELEASE(x) deallocate(x)
program demo
integer, allocatable :: x(:)
integer :: read(3)
if (allocated(x)) RELEASE(x)
if (ready) read(1) = 3; read(*,*) read(2)
where (read>0) read=0
forall (i=1:3) read(i)=i
open(newunit=u,file="in")
end file u
end program
''')
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--json', '--cpp', path]
            plain = list(map(json.loads, subprocess.check_output(cmd).splitlines()))
            self.assertEqual([r['kind'] for r in plain], [
                'program', 'declaration', 'declaration', 'if-stmt', 'if-stmt', 'read',
                'where-stmt', 'forall-stmt', 'open', 'endfile', 'end'])
            self.assertEqual([r['action'] for r in plain if 'action' in r],
                             ['deallocate', 'assignment', 'assignment', 'assignment'])
            self.assertEqual(plain[0]['closing'], len(plain))
            self.assertTrue(all('closing' not in r for r in plain[1:]))
            analyzed = list(map(json.loads, subprocess.check_output([*cmd, '--access']).splitlines()))
            self.assertEqual(analyzed[3]['expressions'][1]['first'], plain[3]['action_token'] + 2)
            self.assertEqual(analyzed[4]['expressions'][1]['first'], plain[4]['action_token'])
            self.assertEqual(analyzed[8]['expression_coverage'], 'complete')
            self.assertEqual([x['role'] for x in analyzed[8]['expressions']], ['newunit','file'])
            for a, b in zip(plain, analyzed):
                for key in ('kind', 'tag', 'action', 'action_token', 'scope', 'closing', 'span'):
                    self.assertEqual(a.get(key), b.get(key))

    def test_expression_regions(self):
        data = b"""subroutine example
real(kind=wp), dimension(0:n, max(m,k)) :: a, b
character(len=n+1,kind=c) :: label
character(min(9,8),ck) :: other
character(kind=ck,len=max(n,1)) :: reversed
character(*,ck) :: assumed
character(len=:,kind=ck), allocatable :: deferred
real, parameter :: x=f(1,2), y=x+3
parameter (u=(x+y), v=merge(1,2,q))
real :: h(:), j(2:*), r(..)
10 if (ok(i)) call obj%run(a(:,i), key=max(x, y), msg='a,b')
if (i) = sum([a,b]); a(lo:hi:step,::2) = f(i)+x+y
outer: do i = 1, size(a,1), 2
if (i>1) b(i,1) = (/1,2/)
end do outer
do while (x < y)
enddo
print *, x, (a(i,1),i=1,n), y
write (*,*) f(x,y), z
read *, z
call empty()
end
"""
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'expr.f90')
            path.write_bytes(data)
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--json', path]
            plain = list(map(json.loads, subprocess.check_output(cmd).splitlines()))
            rows = list(map(json.loads, subprocess.check_output([*cmd, '--expressions']).splitlines()))
            found = []
            previous = 0
            for row in rows:
                coverage = row.pop('expression_coverage')
                parts = []
                for region in row.pop('expressions'):
                    self.assertGreater(region['first'], previous)
                    previous = region['last']
                    self.assertEqual(len(region['tokens']), previous-region['first']+1)
                    a, b = region['span']
                    self.assertGreaterEqual(a, row['span'][0])
                    self.assertLessEqual(b, row['span'][1])
                    parts.append((region['role'], data[a:b].decode()))
                found.append((coverage, parts))
            self.assertEqual(rows, plain)
            self.assertEqual(found, [
                ('complete', []),
                ('complete', [('kind', 'wp'), ('lower_bound', '0'), ('upper_bound', 'n'),
                              ('upper_bound', 'max(m,k)')]),
                ('complete', [('length', 'n+1'), ('kind', 'c')]),
                ('complete', [('length', 'min(9,8)'), ('kind', 'ck')]),
                ('complete', [('kind', 'ck'), ('length', 'max(n,1)')]),
                ('complete', [('kind', 'ck')]),
                ('complete', [('kind', 'ck')]),
                ('complete', [('initializer', 'f(1,2)'), ('initializer', 'x+3')]),
                ('complete', [('parameter', '(x+y)'), ('parameter', 'merge(1,2,q)')]),
                ('complete', [('lower_bound', '2')]),
                ('complete', [('condition', 'ok(i)'), ('argument', 'a(:,i)'),
                              ('argument', 'max(x, y)'), ('argument', "'a,b'")]),
                ('complete', [('selector', 'i'), ('rhs', 'sum([a,b])')]),
                ('complete', [('selector', 'lo'), ('selector', 'hi'), ('selector', 'step'),
                              ('selector', '2'), ('rhs', 'f(i)+x+y')]),
                ('complete', [('loop_start', '1'), ('loop_end', 'size(a,1)'), ('loop_step', '2')]),
                ('complete', [('condition', 'i>1'), ('selector', 'i'), ('selector', '1'), ('rhs', '(/1,2/)')]),
                ('complete', []), ('complete', [('condition', 'x < y')]), ('complete', []),
                ('complete', [('output', 'x'), ('output', 'a(i,1)'), ('loop_variable','i'),
                              ('loop_start','1'), ('loop_end','n'), ('output', 'y')]),
                ('complete', [('output', 'f(x,y)'), ('output', 'z')]),
                ('complete', [('input', 'z')]), ('complete', []), ('complete', []),
            ])

    def test_expression_trees(self):
        cases = [
            ('a+b*c', 'add(a, mul(b, c))'),
            ('a+(b*c)', 'add(a, group(mul(b, c)))'),
            ('a + (b * c)', 'add(a, group(mul(b, c)))'),
            ('a+((b*c))', 'add(a, group(group(mul(b, c))))'),
            ('-a*b', 'neg(mul(a, b))'),
            ('(-a)*b', 'mul(group(neg(a)), b)'),
            ('-(a*b)', 'neg(group(mul(a, b)))'),
            ('-a**2', 'neg(pow(a, 2))'),
            ('a**b**c', 'pow(a, pow(b, c))'),
            ('a**(-b)', 'pow(a, group(neg(b)))'),
            ('a .EQ. b', 'eq(a, b)'),
            ('a == b', 'eq(a, b)'),
            ('.not.a<b.and.c.or.d.eqv.e', 'eqv(or(and(not(lt(a, b)), c), d), e)'),
            ('.foo.x**y.bar.z', 'defined_binary[.bar.](pow(defined_unary[.foo.](x), y), z)'),
            ('f((x))', 'reference[procedure](f, group(x))'),
            ('f(x,mask=b>0)', 'reference[procedure](f, x, keyword[mask](gt(b, 0)))'),
            ('v(i+1:j-1:2)', 'reference[data](v, triplet(lower=add(i, 1), upper=sub(j, 1), stride=2))'),
            ('obj%v(::2)', 'component(obj, reference(v, triplet(stride=2)))'),
            ('CS%h_u(I,j,k)', 'component(CS, reference(h_u, I, j, k))'),
            ('ocean%grid(i,j)%temp(k+1)', 'component(ocean, reference(grid, i, j), reference(temp, add(k, 1)))'),
            ('v(i)%p%f(x)', 'component(reference[data](v, i), p, reference(f, x))'),
            ('points(i)%coords(:)', 'component(reference(points, i), reference(coords, triplet()))'),
            ('points(:)%coords(i)', 'component(reference(points, triplet()), reference(coords, i))'),
            ('obj%names(i)(j:k)', 'reference(component(obj, reference(names, i)), triplet(lower=j, upper=k))'),
            ('[(f(i),i=1,n)]', 'array(implied_do(reference[procedure](f, i), control[i](1, n)))'),
            ('[integer::]', 'array(type_spec(integer))'),
            ("[character(len=8)::'U','V']", "array(type_spec(character, keyword[len](8)), 'U', 'V')"),
            ('(/(1,-2), (3,4)/)', 'array(complex(1, neg(2)), complex(3, 4))'),
        ]
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'tree.f90')
            path.write_text('real, external :: f\nreal :: v(:)\n' +
                            ''.join(f'y = {expr}\n' for expr, _ in cases) + 'call update((x))\n')
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--tree', path]
            lines = subprocess.check_output([*cmd, '--compact'], text=True).splitlines()
            self.assertEqual([line.split(': ')[-1] for line in lines],
                             [tree for _, tree in cases] + ['group(x)'])
            rows = [json.loads(line) for line in subprocess.check_output([*cmd, '--json']).splitlines()]
            for row, (source, _) in zip(rows[2:], cases):
                e, = row['expressions']
                self.assertEqual(e['parse'], 'complete', source)
                tree = e['tree']
                root = tree['nodes'][tree['root']-1]
                self.assertEqual((root['first'], root['last']), (e['first'], e['last']))
                for node in tree['nodes']:
                    self.assertTrue(node['first'] <= node['token'] <= node['last'], node)
                    previous = node['first'] - 1
                    for index in node['children']:
                        child = tree['nodes'][index-1]
                        self.assertTrue(previous < child['first'] <= child['last'] <= node['last'], child)
                        previous = child['last']
                if root['kind'] == 'eq':
                    self.assertEqual(e['tokens'][root['token']-e['first']], source.split()[1])

    def test_literal_grammar(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'atoms.f90')
            path.write_text("""print *, 12_4, .25E-03_Wp, .false._LK, my_kind_'a''b', B'101', O"17", z'Af', (-1,+2.)
print *, 1D0_8, B'12', O'8', 'abc'(1:), 'abc'(:2), 'abc'(:)
print *, Z'gg', B'', 'abc'(1), 'abc'(::2), 'abc'(1:,2:), (.true.,1)
""" + 'x=' + 'a'*32 + '\n')
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--json', path]
            rows = list(map(json.loads, subprocess.check_output([*cmd, '--types']).splitlines()))

            def roots(row):
                return [t['nodes'][t['root']-1] for e in row['expressions'] for t in [e['tree']]]

            first = roots(rows[0])
            self.assertEqual([r['rule'] for r in first], [708, 714, 725, 724, 773, 774, 775, 718])
            self.assertEqual([r['kind_param'] for r in first[:4]], ['4', 'Wp', 'LK', 'my_kind'])
            self.assertEqual((first[1]['exponent_letter'], first[1]['exponent']), ('E', '-03'))
            self.assertEqual([r['radix'] for r in first[4:7]], [2, 8, 16])
            second = roots(rows[1])
            self.assertEqual([r['constraint'] for r in second[:3]], [721, 7117, 7118])
            self.assertEqual([r['type']['category'] for r in second[3:]], ['character']*3)
            self.assertEqual([r['binding'] for r in second[3:]], ['data']*3)
            self.assertEqual([e['parse'] for e in rows[2]['expressions']], ['unsupported']*6)
            features = subprocess.check_output([*cmd, '--std=f95']).splitlines()
            self.assertEqual([json.loads(f)['feature'] for f in features], ['long-name'])
            features = subprocess.check_output([*cmd, '--std=f77', '-L', '1']).splitlines()
            self.assertEqual([json.loads(f)['feature'] for f in features],
                             ['free-form'] + ['literal-kind']*4 + ['boz-literal']*3)

    def test_tree_inspection(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'inspect.F90')
            path.write_bytes(b'#define N 3\r\nreal :: a(N)\r\nx = a(N) + (b*c); y = 2\r\n'
                             b'z = N + &\r\n  &x\r\nw = a**-b\r\nend\r\n')
            def tag(*args):
                return subprocess.check_output([os.environ['FLINT_NATIVE'], 'tag', '--cpp', *args, path],
                                               text=True)
            tree = f'''{path}:3: x = a(N) + (b*c)
  rhs
  └── add
      ├── reference[data]
      │   ├── a
      │   └── 3
      └── group
          └── mul
              ├── b
              └── c
{path}:3: y = 2
  rhs
  └── 2
'''
            self.assertEqual(tag('--tree', '-L', '3'), tree)
            self.assertEqual(tag('--lines=3', '--ascii', '--tree'),
                             tree.translate(str.maketrans('├│└─', '||`-')))
            self.assertEqual(tag('--tree', '-L', '5'),
                             f'{path}:4: z = N + &\n  &x\n  rhs\n  └── add\n      ├── 3\n      └── x\n')
            self.assertIn('rhs: pow(a, neg(b))', tag('--tree', '--compact', '-L', '6'))
            self.assertEqual(tag('--tree', '-L', '8'), '')
            self.assertEqual(tag('-L', '3'), 'E│ x = a(N) + (b*c)\nE│ y = 2\n')
            for mode in ([], ['--expressions'], ['--tree']):
                full = tag('--json', *mode).splitlines(keepends=True)
                self.assertEqual(tag('--json', *mode, '-L', '3:5'), ''.join(full[1:4]))
                self.assertEqual(tag('--json', *mode, '-L', '5-6'), ''.join(full[3:5]))
            for value in ['0', '-1', '2:1', '1:', '1:2:3', 'abc', '9999999999999']:
                result = subprocess.run([os.environ['FLINT_NATIVE'], 'tag', '-L', value, path], capture_output=True)
                self.assertEqual(result.returncode, 2, value)

    def test_conditional_expressions(self):
        source = '''logical :: a,b
integer :: x(2), y(2)
associate (v => (.true. ? x : b ? y : x))
  print *, v
end associate
print *, ((a ? 1 : (b ? 2 : 3))) + 4
call sub(k=(a ? .NiL. : b ? 1 : 2))
print *, f((a ? 1 : .nil.))
print *, (.true. ? 1 : missing)
print *, (a ? 1 : 2.0)
print *, (a ? 1 : .nil.)
call sub((a ? .nil. : .nil.))
call sub((a ? 1 : .nil.) + 2)
print *, (a ? 1)
print *, (a ? : 2)
print *, a ? 1 : 2
print *, (a ? 1 : b ? 2)
end
'''
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'conditional.f90')
            path.write_text(source)
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--types', path]
            rows = map(json.loads, subprocess.check_output([*cmd, '--json']).splitlines())
            regions = {r['line']: r['expressions'][0] for r in rows if r['expressions']}
            def root(line):
                tree = regions[line]['tree']
                return tree['nodes'][tree['root']-1]
            self.assertEqual(root(3)['kind'], 'conditional')
            self.assertEqual([regions[3]['tree']['nodes'][i-1]['kind'] for i in root(3)['children']],
                             ['literal', 'name', 'name', 'name', 'name'])
            self.assertEqual(root(4)['type'], {'category': 'integer', 'rank': 1, 'kind': 'default'})
            self.assertEqual(root(6)['type']['category'], 'integer')
            self.assertEqual(root(7)['type']['category'], 'integer')
            for line in (7, 8):
                self.assertIn('absent', [n['kind'] for n in regions[line]['tree']['nodes']])
            for line in (9, 10):
                self.assertEqual(root(line)['type']['category'], 'unknown')
            for line in range(11, 18):
                self.assertEqual(regions[line]['parse'], 'unsupported')
            text = subprocess.check_output([*cmd, '--compact', '-L', '7'], text=True)
            self.assertIn('.NiL.', text)

    def test_expression_recovery(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'tree.f90')
            path.write_text('x=a**-*\nx=a<b<c\nx=f(a,)\nx=a b\nx=' + '('*150 + 'x' + ')'*150 +
                            '\nx=' + '+'.join(['a']*2000) + '\nx=1\n')
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--tree', '--json', path]
            regions = [json.loads(line)['expressions'][0] for line in subprocess.check_output(cmd).splitlines()]
            self.assertEqual([r['parse'] for r in regions],
                             ['unsupported']*4 + ['depth_limit', 'complete', 'complete'])
            self.assertFalse(any('tree' in r for r in regions[:5]))
            self.assertEqual(len(regions[-2]['tree']['nodes']), 3999)
            self.assertEqual(len(regions[-1]['tree']['nodes']), 1)
            long_tree = subprocess.check_output([os.environ['FLINT_NATIVE'], 'tag', '--tree', '-L', '6', path],
                                                text=True)
            self.assertEqual(long_tree.count('add'), 1999)
            self.assertEqual(long_tree.count('('), long_tree.count(')'))

    def test_expression_occurrences(self):
        data = (b'#define PAIR(x) x,x\r\n#if 0\r\nx=hidden\r\n#endif\r\n'
                b'call f(PAIR(v), key=lo&\r\n&ng + 1)\r\ncall bad(x, f(y]\r\n')
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'expr.F90')
            path.write_bytes(data)
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--expressions', '--cpp', path]
            row, bad = map(json.loads, subprocess.check_output([*cmd, '--json']).splitlines())
            a, b, c = row['expressions']
            self.assertEqual(a['span'], b['span'])
            self.assertEqual(data[slice(*a['span'])], b'PAIR(v)')
            self.assertLess(a['last'], b['first'])
            self.assertEqual(c['tokens'], ['long', '+', '1'])
            self.assertEqual(data[slice(*c['span'])], b'lo&\r\n&ng + 1')
            self.assertEqual(bad['expression_coverage'], 'unsupported')
            self.assertEqual(bad['expressions'], [])
            self.assertEqual(subprocess.check_output(cmd, text=True).splitlines(),
                             [f'{path}:5: argument: {x}' for x in ['v', 'v', 'long + 1']])
            self.assertEqual(path.read_bytes(), data)

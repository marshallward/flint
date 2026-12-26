import json
import os
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path
import unittest

from bulk import compiler
from corpus import lfortran_cases, semantic_counts
from fast import Project
from generate_states import HERE, write_states
from flint.tools.gendoc import generate_docs


class SourceIndexTests(unittest.TestCase):
    def test_lfortran_source_forms(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / 'CMakeLists.txt').write_text('''RUN(NAME free EXTRA_ARGS --fixed-form=false)
RUN(NAME legacy EXTRA_ARGS --fixed-form EXTRAFILES other.f90 stub.c)
RUN(NAME wide EXTRA_ARGS
    --fixed-form --fixed-line-length=132)
RUN(NAME unlimited EXTRA_ARGS --cpp --fixed-form --fixed-line-length=none)
''')
            for name in ('template_one', 'infer_walrus_loop', 'infer_walrus_loop_oracle'):
                (root / (name + '.f90')).touch()
            cases = dict(lfortran_cases(root))
            free = cases['lfortran']
            self.assertNotIn(root / 'free.f90', free)
            self.assertNotIn(root / 'infer_walrus_loop_oracle.f90', free)
            for name in ('template_one', 'infer_walrus_loop', 'legacy', 'other', 'wide', 'unlimited'):
                self.assertIn(root / (name + '.f90'), free)
            self.assertEqual(cases['lfortran/fixed-72'][-2:], [root / 'legacy.f90', root / 'other.f90'])
            self.assertIn('132', cases['lfortran/fixed-132'])
            self.assertIn('--cpp', cases['lfortran/fixed-0-cpp'])
            self.assertIn('0', cases['lfortran/fixed-0-cpp'])

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
    def test_cpp_block_comments(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'comments.F90')
            for eol in (b'\n', b'\r\n', b'\r'):
                data = eol.join([b'#define N 4', b'x = N /* quote " and !', b'#error hidden',
                                 b'*/ + /* **/ 2', b's = "/*" // \'*/\' ! /*', b'#if 0',
                                 b'ignored=1/*disabled*/', b'#endif', b'y = 3/**/+4'])
                path.write_bytes(data)
                cmd = [cli, 'tag', '--tree', '--json', '--cpp', path]
                rows = list(map(json.loads, subprocess.check_output(cmd).splitlines()))
                self.assertEqual([r['line'] for r in rows], [2, 5, 9])
                self.assertEqual([r['expressions'][0]['tokens'] for r in rows],
                                 [['4', '+', '2'], ['"/*"', '//', "'*/'"], ['3', '+', '4']])
                self.assertEqual(data[slice(*rows[-1]['span'])], b'y = 3/**/+4')
                fragments = {}
                cursor = 0
                for line in subprocess.check_output([cli, 'lexemes', '--cpp', path], text=True).splitlines():
                    _, start, end, kind = line.rsplit(':', 3)
                    self.assertEqual(int(start), cursor)
                    fragments[data[cursor:int(end)]] = kind.strip()
                    cursor = int(end)
                self.assertEqual(cursor, len(data))
                self.assertEqual(fragments[b'#error hidden'], 'comment')
                self.assertEqual(fragments[b'/*disabled*/'], 'comment inactive')
                self.assertEqual(fragments[eol], 'newline')
                self.assertEqual(path.read_bytes(), data)
                for invalid in (b'#if 1/0', b'z=1.0Q2'):
                    path.write_bytes(data + eol + invalid)
                    result = subprocess.run(cmd, capture_output=True)
                    self.assertEqual(result.returncode, 2)
                    self.assertIn(b':10:', result.stderr)
            path.write_text('x=1 /* missing end\n')
            self.assertEqual(subprocess.run([cli, 'index', path], capture_output=True).returncode, 0)
            result = subprocess.run(cmd, capture_output=True)
            self.assertEqual(result.returncode, 2)
            self.assertIn(b':1: unterminated CPP block comment', result.stderr)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
    def test_openmp_conditional_source(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'conditional.F90')
            path.write_text('!$omp parallel\n  !$ x = 1 + &\n  !$ 2\n!$omp end parallel\n')
            cmd = [cli, 'tag', '--tree', '--compact', path]
            self.assertEqual(subprocess.check_output(cmd), b'')
            self.assertIn(b'add(1, 2)', subprocess.check_output([*cmd, '--openmp']))
            path.write_text("x=1+&\n!$ 2\ns='ab&\n!$&cd'\n!$ t='ef&\n&gh'\n!$omp barrier\n")
            result = subprocess.check_output([*cmd, '--openmp'], text=True)
            self.assertEqual([s.split('rhs: ')[1] for s in result.splitlines()],
                             ['add(1, 2)', "'abcd'", "'efgh'"])
            path.write_text('c$    integer n\n!$    n=1\n*$   &+2\nc$omp parallel\n')
            self.assertIn(b'add(1, 2)', subprocess.check_output([*cmd, '--openmp', '--fixed-form']))
            path.write_text('#define N 3\n#include "body.inc"\n#if 0\n!$ x=0\n#endif\n')
            (path.parent / 'body.inc').write_text('!$ x = N /* hidden */ + 1\n')
            out = subprocess.check_output([cli, 'tag', '--expanded', '--json', '--cpp', '--openmp', path])
            row, = map(json.loads, out.splitlines())
            self.assertEqual(row['tokens'], ['x', '=', '3', '+', '1'])
            path.write_bytes(b'!$ x=1 /* keep\r\n    */ + 2\r\n#if 0\r\n!$ x=skip\r\n#endif\r\n')
            result = subprocess.run([cli, 'format', '--openmp', '--cpp', '--write', path], capture_output=True)
            self.assertIn(result.returncode, (0, 1))
            self.assertEqual(path.read_bytes(), b'!$ x = 1 /* keep\r\n    */ + 2\r\n#if 0\r\n!$ x=skip\r\n#endif\r\n')

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
    def test_consecutive_operators(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'signs.f90')
            data = b'x=a - -1.0\ny=6./-2.*3.\nz=2.**-2.**2\nx=a-(-1.)\ny=-a*b\nz=a < -b\nx=a + +b\n'
            path.write_bytes(data)
            cmd = [os.environ['FLINT_NATIVE'], 'tag', path]
            trees = subprocess.check_output([*cmd, '--tree', '--compact'], text=True)
            self.assertIn('sub(a, neg(1.0))', trees)
            self.assertIn('mul(div(6., neg(2.)), 3.)', trees)
            self.assertIn('pow(2., neg(pow(2., 2)))', trees)
            self.assertIn('neg(mul(a, b))', trees)
            check = [*cmd, '--json', '--std=f2023', '--strict']
            result = subprocess.run(check, capture_output=True)
            self.assertEqual(result.returncode, 1)
            findings = list(map(json.loads, result.stdout.splitlines()))
            self.assertEqual([f['line'] for f in findings], [1, 2, 3, 7])
            self.assertEqual([data[slice(*f['span'])] for f in findings], [b'-', b'-', b'-', b'+'])
            self.assertTrue(all(f['status'] == 'extension' and not f['allowed'] for f in findings))
            self.assertEqual(subprocess.check_output([*check, '--enable-feature=consecutive-operators']), b'')

    def test_semantic_coverage_counts(self):
        # A nested reference counts toward binding coverage, but only the
        # expression root contributes to category and rank coverage.
        records = [
            {'path': 'x', 'line': 1, 'kind': 'assignment', 'expression_coverage': 'complete',
             'expressions': [
                 {'role': 'rhs', 'parse': 'complete', 'first': 9, 'tokens': ['x', '%', 'F', '(', ')'],
                  'tree': {'root': 2, 'nodes': [
                      {'kind': 'name', 'first': 9},
                      {'kind': 'component', 'children': [1, 3], 'type': {'category': 'unknown', 'rank': 0}},
                      {'kind': 'reference', 'binding': 'unresolved', 'first': 11, 'children': [4]},
                      {'kind': 'name', 'first': 11, 'token': 11}]}},
                 {'role': 'condition', 'parse': 'complete',
                  'tree': {'root': 1, 'nodes': [{'kind': 'name', 'type': {'category': 'logical'}}]}}]},
            {'path': 'x', 'line': 2, 'kind': 'call', 'expression_coverage': 'partial',
             'expressions': [{'role': 'argument', 'parse': 'depth_limit'}]},
            {'path': 'y', 'line': 1, 'kind': 'include', 'expression_coverage': 'unsupported', 'expressions': []},
        ]
        report = semantic_counts(iter(records))
        self.assertEqual(report['files'], 2)
        self.assertEqual(report['statements'], {'complete': 1, 'partial': 1, 'unsupported': 1})
        self.assertEqual(report['regions'], {'complete': 2, 'depth_limit': 1})
        self.assertEqual(report['categories'], {'unknown': 1, 'logical': 1})
        self.assertEqual(report['missing_rank'], {'logical': 1})
        self.assertEqual(report['missing_kind_value'], {'logical': 1})
        self.assertEqual(report['references'], {'unresolved': 1})
        self.assertEqual(report['unknown_roots'], {'component': 1})
        self.assertEqual(report['top_component'], {'f': 1})
        self.assertEqual(report['top_containing_unresolved'], {'f': 1})
        self.assertEqual(report['examples']['parse:argument'], ['x', 2])

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the examples')
    def test_index_case(self):
        checker = Path(os.environ['FLINT_NATIVE']).with_name('index_case')
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            client = root / 'client.F90'
            provider = root / 'provider.f90'
            provider.write_text("""module arrays
  integer, parameter :: isd=1, ied=10, jsd=1, jed=10, nz=3
  real :: h(isd:ied,jsd:jed,nz), eta(isd:ied,jsd:jed,0:nz)
  type state
    real :: var(nz+1)
  end type
end module
""")
            client.write_text("""subroutine work(i,j,k)
  use arrays, only: x=>eta, h, state
  integer :: i,j,k
  type(state) :: a
  x(I,j,k) = h(i,J,K) + a%var(k+1)
end subroutine
""")
            for paths in ((client, provider), (provider, client), ('--retain', client, provider)):
                result = subprocess.run([checker, *paths], capture_output=True, text=True)
                self.assertEqual(result.returncode, 1, result.stderr)
                self.assertIn('5 mismatches in 7 checked subscripts', result.stderr)
                self.assertEqual(result.stdout.splitlines(), [
                    f'{client}:5:5: x dimension 1: saw I, expected i (ijK bounds at {provider}:3)',
                    f'{client}:5:9: x dimension 3: saw k, expected K (ijK bounds at {provider}:3)',
                    f'{client}:5:18: h dimension 2: saw J, expected j (ijk bounds at {provider}:3)',
                    f'{client}:5:20: h dimension 3: saw K, expected k (ijk bounds at {provider}:3)',
                    f'{client}:5:31: var dimension 1: saw k, expected K (K bounds at {provider}:5)',
                ])

            # The same loop index can have different spellings in one expression.
            (root / 'shapes.h').write_text("""#define SZIB_(G) G%IsdB:G%IedB
#define SZJB_(G) G%JsdB:G%JedB
#define SZK_(G) G%ke
#define SZK0_(G) 0:G%ke
#define LAYER K
""")
            text = """#include "shapes.h"
subroutine test(G,GV,nz)
  integer :: i,j,k,nz
  real, dimension(SZIB_(G),SZJB_(G),SZK0_(GV)) :: q,other
  real :: slice(SZIB_(G),SZK_(GV)), profile(nz), opaque(10,20,30)
  real :: ambiguous(G%isd:H%ied), arbitrary(max(1,nz),:)
  do k=1,nz
    q(I-1,J,K+1) = slice(I,k) + profile(k) + other(I,J,K)
    print *, opaque(I,J,K), ambiguous(I), arbitrary(K,1), profile(LAYER)
    print *, profile(k*2), profile(1:K), profile(nz-K), 'q(i,j,k)' ! q(i,j,k)
#if 0
    print *, q(i,j,k)
#endif
  end do
end subroutine
"""
            client.write_bytes(text.replace('\n', '\r\n').encode())
            clean = subprocess.run([checker, '-I', root, client], capture_output=True, text=True)
            self.assertEqual(clean.returncode, 0, clean.stderr)
            self.assertEqual(clean.stdout, '')
            self.assertIn('0 mismatches in 9 checked subscripts', clean.stderr)
            client.write_bytes(text.replace('slice(I,k)', 'slice(I, &\n      &K)').replace('\n', '\r\n').encode())
            bad = subprocess.run([checker, '--retain', f'-I{root}', client], capture_output=True, text=True)
            self.assertEqual(bad.returncode, 1, bad.stderr)
            self.assertEqual(bad.stdout, f'{client}:9:8: slice dimension 2: saw K, expected k (Ik bounds at {client}:5)\n')

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the examples')
    def test_index_case_workers(self):
        checker = Path(os.environ['FLINT_NATIVE']).with_name('index_case')
        with tempfile.TemporaryDirectory() as tmp:
            paths = [Path(tmp, f'unit{i}.f90') for i in range(8)]
            expected = []
            for i, path in enumerate(paths):
                name = 'field' + 'x' * i
                # Exercise report growth and a candidate only in the last dimension.
                path.write_text(f'subroutine work{i}(k,nz)\n  integer :: k,nz\n'
                                f'  real :: {name}(3,nz+1)\n'
                                + f'  print *, {name}(1,k+1)\n' * 20 + 'end subroutine\n')
                expected.extend(f'{path}:{line}:{15 + len(name)}: {name} dimension 2: '
                                f'saw k, expected K (?K bounds at {path}:3)' for line in range(4, 24))
            for workers, flags in ((1, []), (6, []), (1, ['--retain']), (8, ['--retain'])):
                result = subprocess.run([checker, *flags, *paths], capture_output=True, text=True,
                                        env=dict(os.environ, OMP_NUM_THREADS=str(workers)))
                self.assertEqual(result.returncode, 1, result.stderr)
                self.assertIn('160 mismatches in 160 checked subscripts', result.stderr)
                self.assertEqual(result.stdout.splitlines(), expected)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
    def test_fixed_form_records(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'cards.FOR')
            original = (b'C header\r\n      PROGRAM DEMO\r\n      REAL*8 A R\r\n* gap\r\n'
                        b'     1RAY(10)\r\n      INTEGER I\r\n      DO 10 I=1,10\r\n' +
                        b'      ARRAY(I)=I'.ljust(72) + b'+123\r\n'
                        b'   10 CONTINUE\r\n      END')
            path.write_bytes(original)

            def rows(*args):
                return list(map(json.loads, subprocess.check_output([cli, *args, '--json', path]).splitlines()))

            records = rows('tag', '--access')
            self.assertEqual([r['kind'] for r in records],
                             ['program', 'declaration', 'declaration', 'do', 'assignment', 'continue', 'end'])
            self.assertEqual(records[3]['closing'], 6)
            self.assertEqual(records[3]['expressions'][0]['tokens'], ['I'])
            entity, = records[1]['entities']
            self.assertEqual(original[slice(*entity['span'])], b'A R\r\n* gap\r\n     1RAY(10)')
            self.assertEqual(entity['name'], 'ARRAY')
            self.assertEqual(records[4]['expressions'][-1]['tokens'], ['I'])
            self.assertEqual(rows('tag', '--access', '--fixed-line-length=132')[4]['expressions'][-1]['tokens'],
                             ['I', '+', '123'])
            self.assertEqual([h['line'] for h in rows('find', 'array')], [3, 8])
            lexemes = subprocess.check_output([cli, 'lexemes', path], text=True).splitlines()
            offset = 0
            kinds = []
            for row in lexemes:
                _, left, right, kind = row.rsplit(':', 3)
                self.assertEqual(int(left), offset)
                offset = int(right)
                kinds.append(kind.strip())
            self.assertEqual(offset, len(original))
            self.assertIn('sequence', kinds)
            self.assertIn('continuation', kinds)
            self.assertEqual(rows('index', '--extended')[0]['bytes'], len(original))
            path = path.rename(Path(tmp, 'cards.f90'))
            self.assertEqual(rows('tag', '--fixed-form')[0]['name'], 'DEMO')
            path.write_bytes(b'program demo\ndo a_very_long_loop_variable=1,2\nenddo\nend\n')
            path = path.rename(Path(tmp, 'cards.f'))
            free = rows('tag', '--free-form', '--access')
            self.assertEqual(free[0]['name'], 'demo')
            self.assertEqual(free[1]['expressions'][0]['tokens'], ['a_very_long_loop_variable'])

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
    def test_mixed_form_project(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            free = root / 'api.f90'
            free.write_text('module api\ncontains\nsubroutine work(x)\ninteger x\nx=x+1\nend\nend module\n')
            (root / 'decl.inc').write_text('C fixed form\n      integer v a l\n')
            (root / 'action.inc').write_text('* fixed form\n      call wo\n     +rk(val)\n')
            fixed = root / 'driver.FTN'
            fixed.write_text("      subroutine go\n      use api\n      include 'decl.inc'\n"
                             "#if 0\nnot valid\n#endif\n      val=2\n#include \"action.inc\"\n      end\n")
            (root / 'empty.f77').write_text('C heading\n')
            stats = json.loads(subprocess.check_output([cli, 'index', '--cpp', '--json', root]))
            self.assertEqual((stats['files'], stats['subroutines']), (3, 2))
            calls = subprocess.check_output([cli, 'calls', 'go', '--cpp', '--json', root])
            self.assertEqual([r['name'] for r in map(json.loads, calls.splitlines())], ['go', 'api::work'])
            rows = subprocess.check_output([cli, 'tag', '--access', '--cpp', '--json', root])
            assignment, = [r for r in map(json.loads, rows.splitlines())
                           if r['path'] == str(fixed) and r['kind'] == 'assignment']
            node = assignment['expressions'][0]['tree']['nodes'][0]
            self.assertEqual(node['type']['category'], 'integer')
            before = [p.read_bytes() for p in (free, fixed)]
            result = subprocess.run([cli, 'format', '--write', root], capture_output=True)
            self.assertEqual(result.returncode, 2)
            self.assertIn(b'fixed-form', result.stderr)
            self.assertEqual([p.read_bytes() for p in (free, fixed)], before)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
    def test_quiet_exit_status(self):
        cli = os.environ['FLINT_NATIVE']
        fixtures = HERE.parent / 'tests/fixtures'
        for args, status, error in [
            (['find', 'absent'], 1, b''),
            (['uses', 'absent'], 1, b'flint uses: no matching definition: absent\n'),
            (['format', '--only', 'invalid'], 2, b'flint format: unknown rule: invalid\n'),
        ]:
            with self.subTest(args=args):
                result = subprocess.run([cli, *args, fixtures], capture_output=True)
                self.assertEqual((result.returncode, result.stdout, result.stderr), (status, b'', error))

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_project_navigation(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / 'provider.f90').write_text(
                'module api\nprivate\npublic :: work\ntype, public :: Base\nend type\n'
                'contains\nrecursive subroutine work\ncall work\nend\nend module\n')
            (root / 'client.F90').write_text(
                'module client\nuse api, only: run=>work, parent=>Base\n'
                'type, extends(parent) :: Child\nend type\ntype, extends(Child) :: Leaf\nend type\n'
                'contains\nsubroutine go(x)\nclass(parent) :: x\ncall run\ncall run\n'
                'call x%work()\n#ifdef EXTRA\ncall unknown\n#endif\nend\n'
                'subroutine work\nend\nsubroutine other\nreal run(2)\nprint *,run(1)\nend\nend module\n')

            def rows(*args):
                output = subprocess.check_output([cli, *args, '--json', root])
                return [json.loads(line) for line in output.splitlines()]

            self.assertEqual(subprocess.run([cli, 'calls', 'work', root], capture_output=True).returncode, 2)
            self.assertEqual(subprocess.run([cli, 'uses', 'missing', root], capture_output=True).returncode, 1)
            calls = rows('calls', 'GO', '--depth=3', '--cpp')
            self.assertEqual([(r['name'], r['kind']) for r in calls],
                             [('client::go', 'definition'), ('api::work', 'definition'),
                              ('api::work', 'seen'), ('%work', 'unresolved')])
            self.assertEqual(rows('calls', 'go', '-DEXTRA')[-1]['name'], 'unknown')
            self.assertEqual({r['name'] for r in rows('callers', 'API::work')[1:]},
                             {'client::go', 'api::work'})
            self.assertEqual([r['name'] for r in rows('extends', 'Base', '--depth', '2')],
                             ['api::Base', 'client::Child', 'client::Leaf'])
            self.assertEqual([(r['kind'], r['line']) for r in rows('uses', 'Base')],
                             [('import', 2), ('extends', 3), ('declaration', 9)])
            self.assertEqual(sorted(r['line'] for r in rows('uses', 'api::work')), [2, 8, 10, 11])

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_navigation_growth_and_duplicate_sites(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'links.f90')
            targets = [f'worker{i:02}' for i in range(19)]
            missing = [f'missing{i}' for i in range(10)]
            calls = [*reversed(targets), *missing]
            path.write_text('subroutine run\n' +
                            ''.join(f'call {name}\n' for name in calls * 2) +
                            'end\nsubroutine sink\nend\n' +
                            ''.join(f'subroutine {name}\ncall sink\nend\n' for name in targets))

            def children(command, root):
                output = subprocess.check_output([cli, command, root, '--json', path])
                return [json.loads(line) for line in output.splitlines()[1:]]

            rows = children('calls', 'run')
            self.assertEqual([r['name'] for r in rows], targets + missing)
            self.assertEqual([r['line'] for r in rows if r['kind'] == 'unresolved'], list(range(21, 31)))
            self.assertEqual([r['name'] for r in children('callers', 'sink')], targets)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_include_navigation(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp, 'src')
            inc = root / 'include'
            inc.mkdir(parents=True)
            host = root / 'host.F90'
            host.write_text('module m\ncontains\nsubroutine run\ncall first\ncall second\n'
                            'call outside\nend\n#define PROC first\n#include <wrapper.h>\n'
                            '#undef PROC\n#define PROC second\n#include <wrapper.h>\n'
                            '#include <external.inc>\nend module\n')
            (inc / 'wrapper.h').write_text('#include "body.inc"\n')
            body = inc / 'body.inc'
            body.write_bytes(b'! heading\r\nsubroutine PROC\r\n#include "inside.inc"\r\nend\r\n')
            (inc / 'inside.inc').write_text('! comment\ncall helper\ncall missing\n')
            (root / 'helper.f90').write_text("module library\ncontains\ninclude 'helper.inc'\nend module\n")
            (root / 'helper.inc').write_text('\nsubroutine other\nend\n')
            (root / 'local.f90').write_text('subroutine helper\nend\n')
            (Path(tmp) / 'external.inc').write_text('subroutine outside\nend\n')

            def rows(*args):
                cmd = [os.environ['FLINT_NATIVE'], *args, '--json', '-I', inc, '-I', tmp, root]
                return [json.loads(line) for line in subprocess.check_output(cmd).splitlines()]

            calls = rows('calls', 'run', '--depth', '2')
            self.assertEqual([(r['name'], Path(r['path']).name, r['line']) for r in calls],
                             [('m::run', 'host.F90', 3), ('m::first', 'body.inc', 2),
                              ('helper', 'local.f90', 1), ('missing', 'inside.inc', 3),
                              ('m::second', 'body.inc', 2), ('helper', 'local.f90', 1),
                              ('missing', 'inside.inc', 3), ('outside', 'host.F90', 6)])
            self.assertEqual(calls[-1]['kind'], 'unresolved')
            self.assertEqual([(r['name'], r['line']) for r in rows('uses', 'helper')],
                             [('m::first', 2), ('m::second', 2)])
            self.assertEqual(rows('callers', 'm::first')[1]['name'], 'm::run')
            self.assertEqual(rows('calls', 'run', '--exclude', body)[1]['kind'], 'unresolved')
            plain = subprocess.check_output([os.environ['FLINT_NATIVE'], 'calls', 'library::other', root])
            self.assertIn(b'helper.inc:2', plain)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_macro_inventory(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / 'a.F90').write_bytes(
                b'! #ifdef not_a_macro\r\n#undef Local\r\n#ifndef Local\r\n'
                b'#define Maybe(x) x\r\n#endif\r\n#if defined(Maybe) && \\\r\n'
                b'    local > 0x10UL /* ignore */\r\n#endif\r\n#include "unavailable.h"\r\n')
            (root / 'b.F90').write_text('#ifdef Local\n#endif\n')
            result = subprocess.check_output([cli, 'macros', '--json', root])
            counts = {r['name']: r for r in map(json.loads, result.splitlines())}
            self.assertEqual(set(counts), {'Local', 'Maybe', 'local'})
            self.assertEqual(counts['Local'], dict(name='Local', tests=2, before_set=1, defines=0, undefs=1))
            self.assertEqual(counts['Maybe']['before_set'], 1)
            result = subprocess.check_output([cli, 'macros', 'Maybe', '--json', root])
            self.assertEqual([(r['line'], r['directive']) for r in map(json.loads, result.splitlines())],
                             [(4, 'define'), (6, 'if')])

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_index_statistics(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            source = (b'! header\r\n \r\nmodule example\r\ninteger, parameter :: n=1, k=2\r\n'
                      b'type :: pair\r\nreal :: x,y ! components\r\nend type\r\n'
                      b'interface work\r\nmodule procedure step\r\nend interface\r\n'
                      b'contains\r\nsubroutine step(X)\r\nreal :: x, temp\r\nend\r\n'
                      b'#ifdef EXTRA\r\nreal function extra()\r\nend\r\n#endif\r\nend module')
            (root / 'example.F90').write_bytes(source)
            (root / 'empty.f90').touch()

            def run(*args, threads='1'):
                return subprocess.check_output([os.environ['FLINT_NATIVE'], 'index', *args, root],
                                               text=True, env=dict(os.environ, OMP_NUM_THREADS=threads))

            basic = json.loads(run('--json'))
            self.assertEqual(basic, dict(active=False, files=2, lines=19, statements=15,
                                         bytes=len(source), programs=0, modules=1, functions=1, subroutines=1,
                                         submodules=0, separate_procedures=0))
            full = json.loads(run('--extended', '--json'))
            self.assertEqual(full, dict(basic, derived_types=1, interfaces=1, code_lines=15,
                                        comment_lines=1, blank_lines=1, preprocessor_lines=2,
                                        variables=1, parameters=2, dummy_arguments=1, type_components=2))
            self.assertEqual(full, json.loads(run('--json', '--extended', threads='2')))
            self.assertEqual(json.loads(run('--cpp', '--extended', '--json')),
                             dict(full, active=True, functions=0, statements=13))
            self.assertNotIn('Programs', run())
            self.assertNotIn('Declarations', run())
            self.assertIn('Dummy arguments', run('--extended'))
            (root / 'empty.f90').write_bytes(b'\n' * 1000)
            self.assertIn('1,019', run())

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_unnamed_main(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'main.f90')

            def run(*args):
                return subprocess.check_output([cli, *args, path], text=True)

            for body, tag, count in [('end', 'P', 1), ('print *, "hello"\nend', 'E', 2),
                                     ('integer i; end program', 'D', 2), ('100 endprogram', 'P', 1)]:
                with self.subTest(body=body):
                    path.write_bytes(b'! comment\r\n  ' + body.encode())
                    self.assertEqual(run('outline'), f'{path}\n2  program (unnamed)\n')
                    self.assertEqual(run('outline', '--flat'), f'{path}:2:3: program (unnamed)\n')
                    self.assertEqual(json.loads(run('index', '--json'))['programs'], 1)
                    rows = list(map(json.loads, run('tag', '--json').splitlines()))
                    self.assertEqual(len(rows), count)
                    self.assertEqual(rows[0]['tag'], tag)
                    self.assertEqual(rows[0]['implicit_program'], {'closing': count})
                    self.assertEqual([r['scope'] for r in rows], [-1]*count)
                    self.assertEqual(rows[-1]['kind'], 'end')
                    self.assertEqual(rows[0]['span'][0], len(b'! comment\r\n  '))
                    self.assertNotIn('name', rows[0])

            for fragment in ('! empty', 'integer :: i', 'block data init\nend', 'subroutine s\nend'):
                path.write_text(fragment)
                self.assertEqual(json.loads(run('index', '--json'))['programs'], 0)
            for closing in ('end', 'end block data init', 'endblockdata'):
                path.write_text(f'block data init\n{closing}\nprint *, 1\nend\n')
                self.assertEqual(run('outline'), f'{path}\n3  program (unnamed)\n')

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_unnamed_main_between_external_procedures(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'main.f90')
            path.write_text('''subroutine before
end
interface
    subroutine after
    end
end interface
real :: x
call inner
contains
subroutine inner
    x = x + x + x
end
end
subroutine after
    integer :: x
    x = x + x + x
end
''')

            def run(*args):
                return subprocess.check_output([cli, *args, path], text=True)

            self.assertEqual(run('outline'), f'{path}\n 1  subroutine before\n 3  program (unnamed)\n'
                             ' 3  ├── interface\n 4  │   └── subroutine after\n'
                             '10  └── subroutine inner\n14  subroutine after\n')
            stats = json.loads(run('index', '--extended', '--json'))
            self.assertEqual((stats['programs'], stats['subroutines'], stats['variables']), (1, 4, 2))
            rows = list(map(json.loads, run('tag', '--json').splitlines()))
            self.assertEqual(rows[2]['implicit_program'], {'closing': 13})
            self.assertEqual(rows[2]['closing'], 6)
            self.assertEqual([r['scope'] for r in rows],
                             [0, 1, -3, 3, 4, 3, -3, -3, -3, -3, 10, 10, -3, 0, 14, 14, 14])
            report = subprocess.run([cli, 'format', '--only', 'real-addition-parentheses', path],
                                    capture_output=True, text=True)
            self.assertEqual(report.returncode, 1, report)
            self.assertIn(':11: real-addition-parentheses:', report.stdout)
            self.assertNotIn(':16:', report.stdout)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_prefixed_and_separate_procedures(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'units.f90')
            path.write_text('''module demo
interface
    module subroutine step(x)
        integer :: x
    end subroutine
end interface
interface generic_square
    module procedure square
end interface
contains
module pure integer function square(x)
    integer, intent(in) :: x
    square = x*x
end function
end module
submodule (demo) child
contains
module procedure step
    x = square(x)
end procedure
end submodule
module function
end module
submodule (demo:child) grandchild
contains
subroutine again()
    print *, square(1)
endsubroutine
endsubmodule
''')
            cli = os.environ['FLINT_NATIVE']
            def run(*args):
                return subprocess.check_output([cli, *args, path], text=True)

            tree = run('outline')
            self.assertIn('function square', tree)
            self.assertIn('module function', tree)
            self.assertNotIn('module pure', tree)
            self.assertIn('submodule child\n18  └── procedure step', tree)
            self.assertIn('submodule (demo) child', run('outline', '--flat'))
            stats = json.loads(run('index', '--extended', '--json'))
            self.assertEqual((stats['modules'], stats['submodules'], stats['separate_procedures']), (2, 2, 1))
            self.assertEqual((stats['functions'], stats['subroutines'], stats['dummy_arguments']), (1, 2, 2))
            self.assertEqual([(u.kind, u.name) for u in Project(path).units], [
                ('module', 'demo'), ('subroutine', 'step'), ('function', 'square'),
                ('submodule', 'child'), ('procedure', 'step'), ('module', 'function'),
                ('submodule', 'grandchild'), ('subroutine', 'again')])
            run('format', '--only', 'indentation')
            run('docs', 'generate', '--link-format', 'html', '-o', tmp)
            self.assertIn('square', Path(tmp, 'demo.rst').read_text())
            child = Path(tmp, 'demo@child.rst').read_text()
            self.assertIn('step', child)
            self.assertIn('demo.html#flint-demo-1square', child)
            self.assertIn('demo.html#flint-demo-1square', Path(tmp, 'demo@grandchild.rst').read_text())

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_construct_and_scope_ownership(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'nested.f90')
            source = '''subroutine work(x)
    integer :: x, then
    if (x > 0) then
        select case (x)
            case (1)
                local: block
                    integer :: x
                    print *, x
                end block local
            case default
                print *, x
        end select
    else
        if (x < 0) x = then
    end if
end subroutine
'''
            path.write_text(source)
            rows = list(map(json.loads, subprocess.check_output([cli, 'tag', '--json', path]).splitlines()))
            self.assertEqual({r['statement']: r['closing'] for r in rows if 'closing' in r},
                             {1: 16, 3: 15, 4: 12, 6: 9})
            self.assertEqual([r['scope'] for r in rows[5:11]], [1, 6, 6, 6, 1, 1])
            self.assertEqual([r.get('construct', r['scope']) for r in rows[3:]],
                             [3, 4, 4, 6, 6, 6, 4, 4, 4, 3, 3, 3, 1])
            self.assertEqual(rows[12]['kind'], 'branch')
            self.assertEqual(rows[9]['kind'], 'guard')
            cmd = [cli, 'format', '--only', 'indentation', path]
            subprocess.run(cmd, check=True, capture_output=True)
            path.write_text(source.replace('            case default', '        case default'))
            result = subprocess.run(cmd, text=True, capture_output=True)
            self.assertEqual(result.returncode, 1)
            self.assertIn(':10: indentation: expected 12 spaces', result.stdout)
            self.assertEqual(result.stdout.count('indentation:'), 1)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_equivalent_spellings_in_diagnostics(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'spellings.f90')
            source = '''subroutine work(x)
    class(*) :: x
    integer :: i, selectcase(2), selecttype, doubleprecision
    double precision :: &
        a, b, c
    selectcase(1) = 1
    selecttype = 2
    doubleprecision = 3
    select type (x)
        type is (integer)
            select case (x)
                case (1)
                    print *, a + b + c
            end select
        class default
            print *, selecttype + doubleprecision + selectcase(1)
    end select
    do 10 i=1,3
        print *, i
    10 continue
    print *, i
end
'''
            joined = source.replace('select case', 'selectCase').replace('select type', 'SelectType')
            joined = joined.replace('double precision', 'DoublePrecision').replace('do 10', 'do 010')
            for code in (source, joined):
                path.write_text(code)
                rows = list(map(json.loads, subprocess.check_output([cli, 'tag', '--json', path]).splitlines()))
                self.assertEqual([r['kind'] for r in rows[4:7]], ['assignment'] * 3)
                self.assertEqual([rows[i]['closing'] for i in (7, 9, 16)], [16, 13, 19])
                result = subprocess.run([cli, 'format', '--only', 'indentation,real-addition-parentheses', path],
                                        text=True, capture_output=True)
                self.assertEqual(result.returncode, 1, result.stderr)
                self.assertEqual(result.stdout, f'{path}:13: real-addition-parentheses: 3 terms in an '
                                 'unparenthesized real addition chain\n  print *, a + b + c\n')

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_declared_arrays_and_procedures_in_expressions(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'objects.f90')
            source = '''subroutine demo(a, b, f, g)
    double precision A(2,2), b(2,2)
    procedure(real) :: f
    real, external :: g
    real, intrinsic :: max
    print *, a(1,2), b(2,1), f(1,2), g(1,2), max(1.,2.)
contains
    subroutine inner(a, f)
        procedure(real) :: a
        real :: f(2,2)
        print *, a(2,1), f(2,1)
    end subroutine
end subroutine
'''
            path.write_text(source)
            rows = list(map(json.loads, subprocess.check_output([cli, 'tag', '--json', path]).splitlines()))
            self.assertEqual([e['name'] for e in rows[1]['entities']], ['A', 'b'])
            cmd = [cli, 'format', '--only', 'callable-comma-spacing', path]
            subprocess.run([*cmd, '--write'], check=True, capture_output=True)
            expected = source.replace('f(1,2), g(1,2), max(1.,2.)', 'f(1, 2), g(1, 2), max(1., 2.)')
            self.assertEqual(path.read_text(), expected.replace('a(2,1)', 'a(2, 1)'))
            subprocess.run(cmd, check=True, capture_output=True)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_component_names_do_not_hide_host_calls(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'component.f90')
            source = '''subroutine work
    type :: t
        integer :: max
    end type
    block
        integer :: max(2,2)
        print *, max(1,2)
    end block
    print *, max(3,4)
end
'''
            path.write_text(source)
            subprocess.run([cli, 'format', '--only', 'callable-comma-spacing', '--write', path],
                           check=True, capture_output=True)
            self.assertEqual(path.read_text(), source.replace('max(3,4)', 'max(3, 4)'))

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_entity_roles_in_index_and_documentation(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'roles.f90')
            path.write_text('''module roles
    integer, private, parameter :: n = 2
    real, external :: callback
    procedure(real), pointer :: hook => null()
    type :: box
        procedure(real), pointer, nopass :: method => null()
    end type
contains
    function work(F, x) result(y)
        real, external :: f
        real, intrinsic :: sin
        real :: X, y
        y = f(sin(x))
    end function
end module
''')
            stats = json.loads(subprocess.check_output([cli, 'index', '--extended', '--json', path]))
            self.assertEqual((stats['variables'], stats['parameters'], stats['dummy_arguments'],
                              stats['type_components']), (1, 1, 2, 1))
            cmd = [cli, 'docs', 'check', '--arguments', path]
            result = subprocess.run(cmd, capture_output=True, text=True)
            self.assertEqual(result.returncode, 1)
            self.assertEqual([line.split('missing-documentation: ')[1] for line in result.stdout.splitlines()],
                             ['variable roles::hook', 'type roles::box', 'component roles::box::method',
                              'argument roles::work::f', 'argument roles::work::X'])
            strict = subprocess.run([*cmd, '--strict'], capture_output=True, text=True)
            self.assertIn('procedure roles::callback', strict.stdout)
            self.assertIn('variable roles::n', strict.stdout)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_block_subscripts_are_not_call_edges(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            path = root / 'demo.f90'
            path.write_text('''module demo
contains
integer function sample(i,j)
    integer :: i,j
    sample = i+j
end function
subroutine run()
    block
        real :: SAMPLE(2,2), buffer(2,2)
        block
            print *, sample(1,2), Buffer(1,2)
        end block
    end block
end subroutine
end module
''')
            cmd = [cli, 'docs', 'generate', path, '-o', root / 'docs']
            result = subprocess.run(cmd, check=True, capture_output=True, text=True)
            self.assertNotIn('unresolved reference', result.stderr)
            page = root / 'docs/demo.rst'
            self.assertNotIn('Calls into', page.read_text())
            path.write_text(path.read_text().replace('end subroutine', '    print *, sample(1,2)\nend subroutine'))
            subprocess.run(cmd, check=True, capture_output=True)
            self.assertIn('Calls into\n     `sample <flint-demo-1sample_>`__', page.read_text())

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_block_shadowing(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'shadow.f90')
            path.write_text('''subroutine work(arg)
    integer :: arg
    local: block
        real :: arg
        arg = arg + arg + arg
    end block local
    arg = arg + arg + arg
end subroutine
''')
            cli = os.environ['FLINT_NATIVE']
            records = list(map(json.loads, subprocess.check_output([cli, 'tag', '--json', path]).splitlines()))
            self.assertEqual(records[2]['closing'], 6)
            self.assertEqual([r['scope'] for r in records], [0, 1, 1, 3, 3, 3, 1, 1])
            stats = json.loads(subprocess.check_output([cli, 'index', '--extended', '--json', path]))
            self.assertEqual((stats['dummy_arguments'], stats['variables']), (1, 1))
            issues = subprocess.run([cli, 'format', '--only', 'real-addition-parentheses', path],
                                    capture_output=True, text=True)
            self.assertEqual(issues.returncode, 1)
            self.assertIn(':5: real-addition-parentheses:', issues.stdout)
            self.assertNotIn(':7:', issues.stdout)
            docs = subprocess.run([cli, 'docs', 'check', '--arguments', path], capture_output=True, text=True)
            self.assertEqual(docs.returncode, 1)
            self.assertEqual(docs.stdout.count('argument work::arg'), 1)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    @unittest.skipUnless(shutil.which('patch'), 'requires patch')
    def test_patch_paths_and_diagnostics(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            original = b'x=1  \n'
            decoy = root / 'my'
            decoy.write_bytes(original)
            for name in ('my file.f90', 'my\tfile.f90', 'my"file.f90', 'my\\file.f90'):
                path = root / name
                path.write_bytes(original)
                result = subprocess.run([os.environ['FLINT_NATIVE'], 'format', '--diff', name],
                                        cwd=tmp, capture_output=True)
                self.assertEqual(result.returncode, 1, result)
                self.assertTrue(result.stdout.startswith(b'--- "'))
                self.assertIn(b'trailing-whitespace:', result.stderr)
                subprocess.run(['patch', '--batch', '--binary', '--fuzz=0', '-p0'], cwd=tmp,
                               input=result.stdout, capture_output=True, check=True)
                self.assertEqual(decoy.read_bytes(), original)
                self.assertEqual(path.read_bytes(), b'x = 1  \n')
            result = subprocess.run([os.environ['FLINT_NATIVE'], 'format', '--diff', name],
                                    cwd=tmp, capture_output=True)
            self.assertEqual((result.returncode, result.stdout), (1, b''))
            self.assertIn(b'trailing-whitespace:', result.stderr)
            name = 'my\nfile.f90'
            (root / name).write_bytes(original)
            result = subprocess.run([os.environ['FLINT_NATIVE'], 'format', '--diff', '--write', name],
                                    cwd=tmp, capture_output=True)
            self.assertEqual((result.returncode, result.stdout), (2, b''))
            self.assertEqual((root / name).read_bytes(), original)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_diff_preserves_carriage_returns(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'mixed.f90')
            path.write_bytes(b'x=1\r\r\ny=2')
            result = subprocess.run([cli, 'format', '--only', 'assignment-spacing', '--diff', '--write', path],
                                    check=True, capture_output=True)
            self.assertIn(b'-x=1\r\r\n', result.stdout)
            self.assertIn(b'+x = 1\r\r\n', result.stdout)
            self.assertEqual(result.stdout.count(b'\\ No newline at end of file'), 2)
            self.assertEqual(path.read_bytes(), b'x = 1\r\r\ny = 2')

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_spacing_length_guard(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'width.f90')
            full = "x='!" + 'a'*127 + "'"
            fits = "x='" + 'é'*126 + "' ! long comment"
            comment = "x='a' !" + 'b'*505
            data = f"program p\r\ncharacter(150) :: x\r\n{full}\r\n{fits}\r\n{comment}\r\nend program"
            for cli in ([os.environ['FLINT_NATIVE']], [sys.executable, '-m', 'flint']):
                path.write_bytes(data.encode())
                cmd = [*cli, 'format', path, '--only', 'assignment-spacing,line-length']
                for mode in ('--diff', '--write', '--write'):
                    result = subprocess.run([*cmd, mode], cwd=HERE.parent, capture_output=True, text=True)
                    self.assertEqual(result.returncode, 1, result)
                    messages = result.stderr if mode == '--diff' and len(cli) == 1 else result.stdout
                    self.assertIn(':3: statement-length: skipping spacing edits', messages)
                    self.assertIn(':5: line-length: skipping spacing edits', messages)
                    if mode == '--diff':
                        self.assertIn('+x = ', result.stdout)
                        self.assertNotIn("+x = '!", result.stdout)
                        self.assertEqual(path.read_bytes(), data.encode())
                    else:
                        self.assertEqual(path.read_bytes(), data.replace(fits, fits.replace('x=', 'x = ')).encode())

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_outline_tree(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / 'demo.F90'
            path.write_bytes(b'module Demo\r\ntype :: State\r\nend type\r\n'
                             b'interface operator(+)\r\nend interface\r\ncontains\r\n'
                             b'subroutine outer\r\ncontains\r\nsubroutine inner\r\nend\r\nend\r\n'
                             b'#ifdef EXTRA\r\nreal function extra()\r\nend\r\n#endif\r\n'
                             b'end module\r\nprogram driver\r\nend\r\n')

            def run(*args):
                return subprocess.check_output([cli, 'outline', *args, path], text=True)

            tree = (f'{path}\n 1  module Demo\n 2  ├── type State\n 4  ├── interface operator(+)\n'
                    ' 7  ├── subroutine outer\n 9  │   └── subroutine inner\n'
                    '13  └── function extra\n17  program driver\n')
            self.assertEqual(run(), tree)
            self.assertEqual(run('--ascii'), tree.translate(str.maketrans('├│└─', '||`-')))
            self.assertIn(' 7  └── subroutine outer\n 9      └── subroutine inner\n17  program driver', run('--cpp'))
            flat = run('--flat')
            self.assertIn(f'{path}:13:6: function extra\n', flat)
            self.assertNotIn('interface', flat)
            self.assertNotIn('type State', flat)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_command_help(self):
        cli = os.environ['FLINT_NATIVE']
        overview = subprocess.check_output([cli])
        self.assertEqual(overview, subprocess.check_output([cli, '--help']))
        for heading in (b'Explore source', b'Maintain source', b'Inspect source'):
            self.assertIn(heading, overview)
        for detail in (b'--markup', b'--only', b'gendoc', b'check-docs'):
            self.assertNotIn(detail, overview)
        for command in ('index', 'outline', 'tag', 'lexemes', 'format', 'docs', 'docs generate', 'docs check',
                        'calls', 'callers', 'uses', 'extends', 'macros'):
            cmd = [cli, *command.split()]
            page = subprocess.check_output([*cmd, '--help'], text=True)
            self.assertTrue(page.startswith(f'Usage: flint {command} '))
            self.assertEqual(page, subprocess.check_output([*cmd, '-h'], text=True))
            self.assertIn('Examples:', page)
        self.assertEqual(subprocess.check_output([cli, 'docs']), subprocess.check_output([cli, 'docs', '--help']))

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_docs_commands(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            source = root / 'demo.f90'
            source.write_text('module demo\nreal :: missing\nend module\n')
            for cli in ([os.environ['FLINT_NATIVE']], [sys.executable, '-m', 'flint']):
                def run(*args):
                    return subprocess.run([*cli, *args], capture_output=True, cwd=HERE.parent)

                self.assertEqual(run('docs', 'unknown').returncode, 2)
                self.assertEqual(run('docs', '--help').stdout, run('docs').stdout)
                check = run('docs', 'check', source)
                self.assertEqual(check.returncode, 1)
                self.assertIn(b'missing-documentation', check.stdout)
                self.assertEqual(check.stdout, run('check-docs', source).stdout)
                for name, args in [('new', ['docs', 'generate']), ('old', ['gendoc'])]:
                    result = run(*args, source, '-o', root / name, '--index', 'index.rst')
                    self.assertEqual(result.returncode, 0, result.stderr)
                for page in ('demo.rst', 'index.rst'):
                    self.assertEqual((root / 'new' / page).read_bytes(), (root / 'old' / page).read_bytes())
                    for name in ('new', 'old'):
                        (root / name / page).unlink()

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_find_help(self):
        cmd = [os.environ['FLINT_NATIVE'], 'find']
        help_text = subprocess.check_output([*cmd, '--help'])
        self.assertTrue(help_text.startswith(b'Usage: flint find NAME'))
        self.assertIn(b'GV%ke', help_text)
        self.assertIn(b'--context', help_text)
        self.assertNotIn(b'--list-rules', help_text)
        self.assertEqual(subprocess.check_output([*cmd, '-h']), help_text)
        self.assertEqual(subprocess.check_output([*cmd, 'GV%ke', '--help']), help_text)
        missing = subprocess.run(cmd, capture_output=True)
        self.assertEqual(missing.returncode, 2)
        self.assertEqual(missing.stderr, help_text)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_rule_explanations(self):
        cli = os.environ['FLINT_NATIVE']
        cmd = [cli, 'format']
        for rule in subprocess.check_output([*cmd, '--list-rules'], text=True).splitlines():
            expected = subprocess.check_output([sys.executable, '-m', 'flint', 'format', '--explain', rule],
                                               cwd=HERE.parent)
            actual = subprocess.check_output([*cmd, '--config', 'missing.toml', '--explain', rule])
            self.assertEqual(actual, expected, rule)
        result = subprocess.run([*cmd, '--explain=unknown'], capture_output=True)
        self.assertEqual(result.returncode, 2)
        self.assertIn(b'--list-rules', result.stderr)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_completion(self):
        cli = os.environ['FLINT_NATIVE']

        def candidates(*words):
            return subprocess.check_output([cli, 'completion', '--', *words], text=True).splitlines()

        self.assertEqual(candidates('fo'), ['format'])
        self.assertEqual(candidates('outline', '--as'), ['--ascii'])
        self.assertEqual(candidates('outline', '--fl'), ['--flat'])
        self.assertEqual(candidates('do'), ['docs'])
        self.assertEqual(candidates('docs', ''), ['generate', 'check'])
        self.assertEqual(candidates('docs', 'check', '--arg'), ['--arguments'])
        self.assertEqual(candidates('docs', 'check', '--mark'), [])
        self.assertEqual(candidates('docs', 'generate', '--markup', 'do'), ['doxygen'])
        self.assertEqual(candidates('~/gfdl/mom6/sr'), [':files'])
        self.assertEqual(candidates('src'), [':files'])
        self.assertNotIn('completion', candidates(''))
        self.assertEqual(candidates('format', '--on'), ['--only'])
        self.assertEqual(candidates('format', '--explain', 'op'), ['operator-spacing'])
        self.assertEqual(candidates('format', '--explain=ind'), ['--explain=indentation'])
        self.assertEqual(candidates('format', '--only', ''),
                         subprocess.check_output([cli, 'format', '--list-rules'], text=True).splitlines())
        self.assertEqual(candidates('format', '--skip=indentation,ass'), ['--skip=indentation,assignment-spacing'])
        self.assertEqual(candidates('gendoc', '--call-graphs', 'd'), ['dot', 'd2'])
        self.assertEqual(candidates('gendoc', '--markup=do'), ['--markup=doxygen'])
        self.assertEqual(candidates('find', 'x', '--j'), ['--json'])
        self.assertEqual(candidates('index', '--j'), ['--json'])
        self.assertEqual(candidates('index', '--ext'), ['--extended'])
        self.assertIn('--dependency', candidates('tag', '--depend'))
        self.assertEqual(candidates('calls', 'run', '--dependency', ''), [':files'])
        self.assertEqual(candidates('format', '--', '--on'), [':files'])
        self.assertEqual(candidates('gendoc', '-o', ''), [':dirs'])
        self.assertEqual(subprocess.run([cli, 'completion', 'unknown'], capture_output=True).returncode, 2)
        for shell, name in [('bash', 'flint.bash'), ('fish', 'flint.fish'), ('zsh', '_flint')]:
            script = HERE.parent / 'completions' / name
            if shutil.which(shell):
                subprocess.run([shell, '-n', script], check=True)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE') and shutil.which('bash'), 'requires native CLI and bash')
    def test_bash_completion(self):
        env = dict(os.environ, PATH=str(Path(os.environ['FLINT_NATIVE']).parent) + os.pathsep + os.environ['PATH'])
        script = '''
source "$1"
COMP_WORDS=(flint '~/gfdl/mom6/sr')
COMP_CWORD=1
_flint
printf '%s\\n' "${COMPREPLY[@]}"
COMP_WORDS=(flint format --only = ass)
COMP_CWORD=4
_flint
printf '%s\\n' "${COMPREPLY[@]}"
COMP_WORDS=(flint format --config "a f")
COMP_CWORD=3
_flint
printf '%s\\n' "${COMPREPLY[@]}"
PATH=/nonexistent
_flint
test "${#COMPREPLY[@]}" = 0
'''
        with tempfile.TemporaryDirectory() as tmp:
            env['HOME'] = tmp
            Path(tmp, 'gfdl/mom6/src').mkdir(parents=True)
            Path(tmp, 'a file.toml').touch()
            completion = HERE.parent / 'completions/flint.bash'
            output = subprocess.check_output(['bash', '-c', script, 'bash', completion],
                                             cwd=tmp, env=env, text=True, stderr=subprocess.STDOUT)
            self.assertEqual(output.splitlines(), ['~/gfdl/mom6/src', 'assignment-spacing', 'a file.toml'])

    @unittest.skipUnless(os.getenv('FLINT_NATIVE') and shutil.which('tcsh'), 'requires native CLI and tcsh')
    def test_tcsh_completion(self):
        shell = shutil.which('tcsh')
        script = 'source completions/flint.tcsh; complete flint'
        for path in (str(Path(os.environ['FLINT_NATIVE']).parent), '/nonexistent'):
            result = subprocess.run([shell, '-f', '-c', script], cwd=HERE.parent,
                                    env=dict(os.environ, PATH=path), capture_output=True, text=True)
            self.assertEqual(result.stderr, '')
            if path == '/nonexistent':
                self.assertEqual(result.stdout, '')
            else:
                self.assertIn('flint completion --', result.stdout)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_native_language_extensions(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            path = root / 'demo.F90'

            def run(command, *options, status=0):
                result = subprocess.run([cli, command, path, *options], capture_output=True)
                self.assertEqual(result.returncode, status, result.stderr)
                if status == 2:
                    self.assertIn(b'Q exponent is a nonstandard Fortran extension', result.stderr)
                return result

            for literal in (b'1.23q-01', b'1.5Q2', b'1Q+2', b'.5q0', b'1.q0',
                            b'1.23q-&\r\n        &01', b'1.23&\r\n        &q-01',
                            b'1.23Q&\r\n        &+01'):
                original = b'! header\r\nx=' + literal + b'\r\n'
                path.write_bytes(original)
                self.assertIn(b'demo.F90:2:', run('index', status=2).stderr)
                run('format', '--write', '--no-standard', '--standard', status=2)
                self.assertEqual(path.read_bytes(), original)
                run('format', '--write', '--no-standard')
                self.assertEqual(path.read_bytes(), original.replace(b'x=', b'x = '))

            path.write_bytes(b'x=1.e2+1D-2+1.0_quad+1_quad ! 1Q2\n'
                             b'if (x.eq.q) print *, "1.0q0", 4_"Q", "x&\n&1Q2"\n')
            self.assertEqual(run('lexemes', '--standard').stdout, run('lexemes', '--no-standard').stdout)
            path.write_text('#define VALUE(x) (x + 1.2\\\nQ2)\nx=VALUE(1)\n')
            run('tag', status=2)
            run('tag', '--cpp', status=2)
            self.assertIn(b'"1.2Q2"', run('tag', '--cpp', '--json', '--no-standard').stdout)
            path.write_text('#include "value.h"\nx=VALUE\n')
            for content in ('#define VALUE 1.0q0', 'real, parameter :: VALUE = 1.0Q0'):
                (root / 'value.h').write_text(content + '\n')
                self.assertIn(b'value.h:1:', run('index', '--cpp', status=2).stderr)
                run('index', '--cpp', '--no-standard')
            path.write_text('#if 0\nx=1q2\n#endif\nx=VALUE\n')
            run('index', '--cpp')
            run('index', '-DVALUE=1Q2', status=2)
            run('index', '-DVALUE=1Q2', '--no-standard')

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_native_documentation(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            path = root / 'api.F90'
            path.write_text('''!> The API: use `advance` to update a field.
module API
  private
  public :: advance
  !> State vector.
  type :: field
    real :: val !< Value [m].
  end type field
  !> Generic entry.
  interface advance
    module procedure step
  end interface
contains
  !> Step once.
  subroutine step(x)
    type(field), intent(inout) :: x !< The state.
    x%val = x%val + 1
  end subroutine
end module
''')
            (root / 'client.f90').write_text('''module Client
  use API, only: advance
contains
  subroutine run(x)
    real :: x
    call advance(x)
  end subroutine
end module
''')
            cli = os.environ['FLINT_NATIVE']
            for source in (HERE.parent / 'tests/fixtures', root):
                expected, actual = root / source.name / 'python', root / source.name / 'native'
                subprocess.run([sys.executable, '-m', 'flint', 'gendoc', source, '-o', expected],
                               cwd=HERE.parent, check=True)
                subprocess.run([cli, 'gendoc', source, '-o', actual], check=True)

                def pages(directory):
                    return {p.name: p.read_bytes() for p in directory.glob('*.rst')}

                self.assertTrue(pages(expected))
                self.assertEqual(pages(expected), pages(actual))

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_isolated_binding_failures(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            files = []
            for name, code in (
                ('api', 'module api; real field(2,2); end module'),
                ('client', 'program demo; use api; print *, field(1,2),max(1,2); end'),
                ('a', 'module aux; real f(2,2); end module'),
                ('b', 'module aux; contains; real function f(i,j); end; end module'),
                ('ambiguous', 'subroutine run; use aux, only: f; print *,f(1,2); end'),
                ('broken', 'module unfinished'),
            ):
                files.append(root / (name + '.f90'))
                files[-1].write_text(code + '\n')
            cmd = [os.environ['FLINT_NATIVE'], 'format', '--only', 'callable-comma-spacing', '--diff']
            for order in (files, files[::-1]):
                result = subprocess.run([*cmd, *order], text=True, capture_output=True)
                self.assertEqual(result.returncode, 1, result)
                self.assertEqual(result.stdout.count('--- '), 1)
                self.assertIn('+program demo; use api; print *, field(1,2),max(1, 2); end', result.stdout)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_equivalent_procedure_attributes_and_keyword_names(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp, 'm.f90')
            for decl in ('real f; external f', 'external f; real f', 'real, external :: f'):
                text = ('module m\ncontains\nsubroutine run(f)\n' + decl +
                        '\nprint *, f(1,2), open(1,2)\nopen(10,file="test")\nend\n'
                        'integer function open(i,j)\ninteger i,j\nopen=i+j\nend\nend module\n')
                src.write_text(text)
                subprocess.run([os.environ['FLINT_NATIVE'], 'format', '--only', 'callable-comma-spacing',
                                '--write', src], check=True, capture_output=True)
                self.assertEqual(src.read_text(), text.replace('(1,2)', '(1, 2)'))

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_indexed_imports_and_included_declarations(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / 'fields.inc').write_text('integer :: extra(2,2)\n')
            fields = [f'field_{i}' for i in range(40)]
            src = root / 'main.F90'
            code = ('module api\n' + ''.join(f'integer :: {key}(2,2)\n' for key in fields)
                    + 'end module\nsubroutine run\n'
                    + ''.join(f'use api, only: local_{key} => {key}\n' for key in fields)
                    + '#include "fields.inc"\n'
                    + ''.join(f'print *, local_{key}(1,2)\n' for key in fields)
                    + 'print *, extra(1,2), max(1,2)\nend\n')
            src.write_text(code)
            subprocess.run([os.environ['FLINT_NATIVE'], 'format', '--cpp', '--write',
                            '--only', 'callable-comma-spacing', src], check=True, capture_output=True)
            self.assertEqual(src.read_text(), code.replace('max(1,2)', 'max(1, 2)'))

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_cross_file_binding_consumers(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            api = root / 'api.f90'
            client = root / 'client.f90'
            api.write_text('''module api
real :: field(2,2), x, y, z
contains
integer function f(i,j)
integer i,j
f=i+j
end
end module
''')
            text = '''module client
integer :: f(2,2), x, y, z
contains
subroutine run
print *, f(1,2), x+y+z
block
use api, only: f, local=>field, x, y, z
print *, f(1,2), local(1,2), x+y+z
end block
print *, f(1,2)
end
end module
'''
            client.write_text(text)
            args = [cli, 'format', '--only', 'callable-comma-spacing,real-addition-parentheses']
            for files in ([client, api], [api, client]):
                result = subprocess.run([*args, '--diff', *files], capture_output=True, text=True)
                self.assertEqual(result.returncode, 1, result)
                self.assertEqual(result.stderr.count('real-addition-parentheses:'), 1)
                self.assertIn(':8: real-addition-parentheses:', result.stderr)
                self.assertIn('+print *, f(1, 2), local(1,2), x+y+z', result.stdout)
                self.assertEqual(result.stdout.count('+print'), 1)
            client.write_text(api.read_text() + text)
            subprocess.run([cli, 'format', '--only', 'callable-comma-spacing', '--write', client],
                           capture_output=True, check=True)
            self.assertEqual(client.read_text(), api.read_text() + text.replace('f(1,2), local', 'f(1, 2), local'))

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_multiple_unnamed_callers(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            for name in ('a', 'b'):
                (root / (name + '.f90')).write_text('call work\nend\n')
            (root / 'work.f90').write_text('subroutine work\nend\n')
            subprocess.run([os.environ['FLINT_NATIVE'], 'docs', 'generate', root, '-o', root / 'docs',
                            '--call-graphs', 'dot'], check=True)
            page = (root / 'docs/External.rst').read_text()
            anchors = [line.strip() for line in page.splitlines() if '.. _flint-' in line]
            self.assertEqual(len(set(anchors)), 3)
            graph = (root / 'docs/callers-flint-external-1work.dot').read_text()
            self.assertEqual(len({line for line in graph.splitlines() if ' -> "External::work"' in line}), 2)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_diamond_imports(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp, 'diamond.f90')
            src.write_text('module base; contains; subroutine work; end; end module\n' +
                           ''.join(f'module m{i}{c}\n' +
                                   (f'use m{i-1}a\nuse m{i-1}b\n' if i else 'use base\n') +
                                   'end module\n' for i in range(32) for c in 'ab') +
                           'subroutine run; use m31a; call work; print *,max(1,2); end\n')
            subprocess.run([os.environ['FLINT_NATIVE'], 'docs', 'generate', src, '-o', tmp,
                            '--call-graphs', 'dot'], check=True, timeout=10)
            graph = Path(tmp, 'callees-flint-external-1run.dot').read_text()
            self.assertEqual(graph.count('"External::run" -> "base::work"'), 1)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_project_import_resolution(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            source = root / 'project.f90'
            source.write_text('''module api
contains
subroutine step()
end subroutine
end module
module facade
use api, only: advance => step
end module
module other
contains
subroutine step()
end subroutine
end module
module client
contains
subroutine run()
use facade, only: go => advance
use api
use other
call go()
call step()
end subroutine
end module
''')
            cmd = [cli, 'docs', 'generate', source, '-o', root / 'docs', '--link-format', 'html',
                   '--reports', root / 'reports']
            result = subprocess.run(cmd, check=True, capture_output=True, text=True)
            self.assertIn('client::run: step: ambiguous reference', result.stderr)
            self.assertIn('`go <api.html#flint-api-1step>`__', (root / 'docs/client.rst').read_text())
            source.write_text(source.read_text().replace('use other\n', 'use api, only: step\n'))
            result = subprocess.run(cmd, check=True, capture_output=True, text=True)
            self.assertEqual(result.stderr, '')
            self.assertIn('`step <api.html#flint-api-1step>`__', (root / 'docs/client.rst').read_text())

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_project_calls_and_missing_wildcard_import(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            source = root / 'project.f90'
            code = '''module api
contains
subroutine work()
end
subroutine sum()
end
end module
module client
contains
subroutine run()
use iso_fortran_env
use api
real, external :: value
if (.true.) call work
call sum()
print *, value(2), max(1,2)
end
end module
real function value(i)
integer i
value=i
end
'''
            for i, imports in enumerate(('use iso_fortran_env\nuse api', 'use api\nuse iso_fortran_env')):
                source.write_text(code.replace('use iso_fortran_env\nuse api', imports))
                out = root / str(i)
                result = subprocess.run([cli, 'docs', 'generate', source, '-o', out, '--link-format', 'html',
                                         '--call-graphs', 'dot'], check=True, capture_output=True)
                self.assertEqual(result.stderr, b'')
                page = (out / 'client.rst').read_text()
                graph = (out / 'callees-flint-client-1run.dot').read_text()
                for name in ('work', 'sum', 'value'):
                    self.assertIn(f'`{name} <', page)
                    self.assertIn(name, graph)
                self.assertNotIn('max', graph)
                self.assertEqual(graph.count(' -> '), 3)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_native_doc_options(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = root / 'src'
            headers = src / 'headers'
            vendor = src / 'vendor'
            headers.mkdir(parents=True)
            vendor.mkdir()
            (vendor / 'bad.f90').write_text('#error excluded\n')
            (src / 'alias.f90').symlink_to(vendor / 'bad.f90')
            (src / 'absent.f90').symlink_to(vendor / 'missing.f90')
            (headers / 'names.h').write_text('#define NAME Step\n')
            (src / 'api.f90').write_text('''#include "names.h"
module API
contains
subroutine NAME()
end subroutine
end module
''')
            (src / 'demo.f90').write_text('''module Demo
use API, only: Step
use library, only: send => transmit
contains
subroutine run()
call Step()
call send()
if (ready()) write(*,*) 1
call write()
end subroutine
subroutine write()
end subroutine
end module
''')
            command = ['gendoc', src, '--exclude', vendor, '--link-format', 'html',
                       '--index', 'contents.rst', '--index-title', 'Résumé', '--call-graphs', 'dot']
            for executable, name in (([sys.executable, '-m', 'flint'], 'py'), ([cli], 'native')):
                result = subprocess.run([*executable, *command, '-j', '2', '-o', root / name,
                                         '--reports', root / name / 'reports'], cwd=HERE.parent,
                                        capture_output=True, text=True)
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertIn('ready: unresolved reference', result.stderr)
                self.assertNotIn('write: unresolved', result.stderr)
            for expected in (root / 'py').rglob('*'):
                if expected.is_file():
                    actual = root / 'native' / expected.relative_to(root / 'py')
                    self.assertEqual(actual.read_bytes(), expected.read_bytes(), expected.name)
            for invalid in ('API.rst', '../outside.rst', 'index.md'):
                result = subprocess.run([cli, *command, '-o', root / 'invalid', '--index', invalid],
                                        capture_output=True)
                self.assertEqual(result.returncode, 2)
                self.assertFalse((root / 'invalid').exists())
            (headers / 'names.h').unlink()
            result = subprocess.run([cli, *command, '-o', root / 'invalid', '--reports', root / 'errors'],
                                    capture_output=True)
            self.assertEqual(result.returncode, 2)
            self.assertIn('names.h', (root / 'errors/parse.log').read_text())

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_native_graphs(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            source = root / 'demo.F90'
            source.write_text('''module Demo
private
public :: run
contains
recursive subroutine run()
call work()
call work()
end subroutine
subroutine work()
call run()
call helper()
contains
subroutine helper()
call missing()
end subroutine
end subroutine
end module
subroutine driver()
use Demo, only: start => run
call start()
end subroutine
''')
            for depth, extra in [(1, []), (2, ['--include-private'])]:
                options = ['gendoc', source, '--graph-depth', str(depth), *extra]
                expected, actual = root / f'py{depth}', root / f'native{depth}'
                subprocess.run([sys.executable, '-m', 'flint', *options, '--call-graphs', 'dot',
                                '-o', expected], cwd=HERE.parent, check=True)
                subprocess.run([cli, *options, '--call-graphs=dot', '-o', actual], check=True)
                files = {f.name: f.read_bytes() for f in expected.glob('*.dot')}
                self.assertIn('callees-flint-demo-1run.dot', files)
                self.assertEqual(files, {f.name: f.read_bytes() for f in actual.glob('*.dot')})
                subprocess.run([cli, *options, '--call-graphs', 'd2', '-o', actual], check=True)
                self.assertEqual({f.stem for f in actual.glob('*.d2')}, {Path(f).stem for f in files})
                graph = (actual / 'callees-flint-demo-1run.d2').read_text()
                self.assertIn('m_demo.flint-demo-1run -> m_demo.flint-demo-1work', graph)
                self.assertEqual('helper' in graph, depth == 2)
                self.assertNotIn('missing', graph)
            subprocess.run([cli, 'gendoc', source, '--call-graphs', 'dot', '--graph-depth=0',
                            '-o', root / 'zero'], check=True)
            self.assertFalse(list((root / 'zero').glob('*.dot')))

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_native_markup(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            source = root / 'demo.F90'
            source.write_text(r'''!> Example.
module demo
contains
!> See [method](@ref method) and \cite Paper2001.
!!
!! \f{eqnarray*}{
!! x & = & y \\
!! z & = & t
!! \f}
!!
!! \verbatim
!!   |-- root
!!   \unknown
!! \endverbatim
!!
!! \param[in] x Sample.
subroutine advance(x)
real, intent(in) :: x !< Value \f$ |x| \f$.
                      !!
                      !! .. math::
                      !!
                      !!    x^2
end subroutine
!> \namespace method
!! \section method Details
!!
!! | Symbol | Parameter |
!! | --- | --- |
!! | \f$ |x| \f$ | <code>X_SCALE</code> |
end module
''')
            for mode in ('rst', 'doxygen'):
                expected, actual = root / mode, root / ('native-' + mode)
                subprocess.run([sys.executable, '-m', 'flint', 'gendoc', source, '--markup', mode,
                                '-o', expected], cwd=HERE.parent, check=True)
                subprocess.run([cli, 'gendoc', source, '--markup=' + mode, '-o', actual], check=True)
                self.assertEqual((expected / 'demo.rst').read_bytes(), (actual / 'demo.rst').read_bytes())
            for comment in (r'\unknown arg', r'\f$ x', r'\verbatim unclosed'):
                source.write_text(f'!> {comment}\nmodule demo\nend module\n')
                result = subprocess.run([cli, 'gendoc', source, '--markup', 'doxygen', '-o', actual],
                                        capture_output=True, text=True)
                self.assertEqual(result.returncode, 2)
                self.assertIn('Unsupported Doxygen command', result.stderr)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_native_check_docs(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            path = root / 'demo.F90'
            (root / 'outer.h').write_text('#include "inner.h"\n')
            (root / 'inner.h').write_text('#ifdef ENABLE\ninteger :: missing\n#endif\n')
            path.write_text('''!> Demo.
module Demo
#include "outer.h"
private
integer, parameter :: hidden = 1
!>@{ Group description.
real :: first, second
!>@}
real :: third, &
        fourth !< Fourth only.
contains
subroutine run(x, y)
real :: x !< Input.
real :: local
end subroutine
end module
''')
            cli = os.environ['FLINT_NATIVE']
            cmd = [cli, 'check-docs', path, '-DENABLE']
            result = subprocess.run(cmd, text=True, capture_output=True)
            self.assertEqual(result.returncode, 1)
            self.assertEqual(result.stdout.splitlines(), [
                f'{root}/inner.h:2: missing-documentation: variable Demo::missing',
                f'{path}:9: missing-documentation: variable Demo::third'])
            cmd.extend(['--defer-include', root / 'inner.h'])
            result = subprocess.run(cmd, text=True, capture_output=True)
            self.assertEqual(result.stdout.splitlines(), [f'{path}:9: missing-documentation: variable Demo::third'])
            result = subprocess.run([*cmd, '--strict', '--arguments'], text=True, capture_output=True)
            self.assertEqual(result.returncode, 1)
            self.assertIn('variable Demo::hidden', result.stdout)
            self.assertIn('argument Demo::run::y', result.stdout)
            self.assertIn('subroutine Demo::run', result.stdout)
            self.assertIn('5 undocumented API entities', result.stderr)
            path.write_text('module ok\nend module\n')
            self.assertEqual(subprocess.run(cmd, capture_output=True).returncode, 0)
            path.write_text('#include "absent.h"\n')
            self.assertEqual(subprocess.run(cmd, capture_output=True).returncode, 2)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
    def test_buffered_tag_json(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'long.f90')
            literal = "'" + 'a' * 18000 + '"\t\\' + "'"
            names = ['x'] * 300
            path.write_text("program p\ninteger :: x\nprint *, " + literal +
                            "\nprint *, " + ','.join(names) + "\nend program\n")
            def rows(mode):
                output = subprocess.check_output([os.environ['FLINT_NATIVE'], 'tag', mode, '--json', path])
                return list(map(json.loads, output.splitlines()))

            access = rows('--access')
            self.assertEqual(access[2]['expressions'][0]['tokens'], [literal])
            self.assertEqual([e['tokens'][0] for e in access[3]['expressions']], names)
            deps = rows('--dependencies')
            self.assertEqual([a['name'] for a in deps[3]['accesses']], names)
            self.assertEqual([r['line'] for r in deps], [1, 2, 3, 4, 5])

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
    def test_language_profiles(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'features.F90')
            data = b'''program sample
integer(8) :: i, a(10)
typeof(a) :: copy
classof(obj) :: c
forall (integer(4) :: i=1:10, a(i)>0) a(i)=i
outer: do concurrent(i=1:size(a,1):2, a(i)>0) &
     shared(a) reduce(+:total)
  total=total+a(i)
end do outer
print *, i, "forall ?"
if (bad) error stop f(1,2), quiet=flag
if (bad) pause
if (i) 10,20,30
go to (10,20,30), i
do 10 i=1,10
10 continue
do 20 i=1,10
20 a(i)=0
x=(ok ? 1 : 0)
forall(i)=1
typeof(i)=2
end
'''
            path.write_bytes(data)
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--json', path]

            def rows(*flags):
                return list(map(json.loads, subprocess.check_output([*cmd, *flags]).splitlines()))

            features = rows('--features', '--std=f2018')
            self.assertEqual([f['feature'] for f in features], [
                'free-form', 'typeof', 'classof', 'forall', 'typed-forall', 'do-concurrent', 'locality',
                'reduce-locality', 'error-stop', 'quiet', 'pause', 'arithmetic-if', 'computed-goto',
                'label-do', 'nonblock-do', 'conditional'])
            self.assertEqual([f['feature'] for f in rows('--std', 'f2018')], [
                'typeof', 'classof', 'reduce-locality', 'pause', 'arithmetic-if', 'nonblock-do', 'conditional'])
            self.assertEqual([f['feature'] for f in rows('--std=f2023', '--disable-feature=forall',
                                                       '--enable-feature', 'pause')],
                             ['forall', 'arithmetic-if', 'nonblock-do'])
            self.assertEqual([f['feature'] for f in rows('--std=f95', '-L', '5')], ['typed-forall'])
            self.assertEqual([rows('--features', '--std', year, '-L', '5')[0]['status']
                              for year in ('f90','f95','f2008','f2018')],
                             ['not-introduced','standard','standard','obsolescent'])
            self.assertEqual([rows('--features', '--std', year, '-L', '13')[0]['status']
                              for year in ('f77','f90','f2018')], ['standard','obsolescent','deleted'])
            self.assertEqual(data[slice(*features[7]['span'])], b'reduce')
            self.assertEqual(features[7]['line'], 7)
            self.assertEqual(features[7]['column'], 16)
            for arg in ('--std=f2015', '--enable-feature=typo', '--disable-feature=typo'):
                self.assertEqual(subprocess.run([*cmd, arg], capture_output=True).returncode, 2)
            check = [*cmd, '--std=f2018', '--strict', '--features', '-L', '6:7']
            self.assertEqual(subprocess.run(check, capture_output=True).returncode, 1)
            self.assertEqual(subprocess.run([*check, '--enable-feature=reduce-locality'],
                                            capture_output=True).returncode, 0)
            trees = rows('--access')
            self.assertEqual([r['role'] for r in trees[4]['expressions']],
                             ['kind', 'loop_start', 'loop_end', 'mask', 'lhs', 'rhs'])
            self.assertEqual([r['role'] for r in trees[9]['expressions']], ['condition','stop_code','quiet'])
            deps = rows('--dependencies')
            indices = [[a.get('index_token') for a in r['accesses'] if a['name']=='i'] for r in deps]
            self.assertEqual(len(set(indices[4])), 1)
            self.assertTrue(indices[4][0])
            self.assertTrue(indices[5][0])
            self.assertEqual(indices[5], indices[6])
            self.assertNotEqual(indices[4][0], indices[6][0])
            self.assertEqual(indices[8], [None])
            # A policy override changes permission but never the historical status.
            listing = subprocess.check_output([cmd[0], 'tag', '--list-features', '--std=f2008',
                                               '--enable-feature=reduce-locality', '--json'])
            catalog = {r['feature']: r for r in map(json.loads, listing.splitlines())}
            self.assertEqual(len(catalog), len(listing.splitlines()))
            self.assertTrue(catalog['reduce-locality']['allowed'])
            self.assertEqual(catalog['reduce-locality']['status'], 'not-introduced')
            self.assertEqual(catalog['forall']['status'], 'standard')
            self.assertEqual(catalog['entry']['status'], 'obsolescent')
            self.assertEqual(catalog['pause']['deleted'], 1995)
            self.assertEqual(catalog['arithmetic-if']['deleted'], 2018)
            path.write_text('''program p
integer :: i, a(10)
forall(i=1:10)
  a(i)=i
end forall
print *, i
do concurrent(i=1:n:) local(x)
end do
do concurrent(i=1:n) reduce(+:)
end do
do concurrent(i=1:n) default(foo)
end do
do concurrent(i=1:n) local(x,)
end do
do concurrent(i=1:n, j=2:m, test(i,j)) reduce(max:x,y)
end do
end program
''')
            trees = rows('--access')
            for line in (7, 9, 11, 13):
                self.assertEqual(trees[line-1]['expression_coverage'], 'unsupported')
            self.assertEqual(trees[14]['expression_coverage'], 'complete')
            deps = rows('--dependencies')
            self.assertTrue(all('index_token' in a for a in deps[3]['accesses'] if a['name']=='i'))
            self.assertNotIn('index_token', deps[5]['accesses'][0])
            path.write_text('      PROGRAM P\n      DO 10 I=1,N\n      DO 10 J=1,N\n   10 CONTINUE\n      END\n')
            self.assertEqual([f['feature'] for f in rows('--features','--fixed-form')],
                             ['fixed-form','nonblock-do','nonblock-do'])

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
    def test_import_evidence(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            app = root / 'app.f90'
            def report(source, *flags):
                app.write_text('program app\n' + source + '\nend program\n')
                out = subprocess.check_output([cli, 'tag', '--unresolved', '--json', app, *flags])
                return [a for row in map(json.loads, out.splitlines()) for a in row['accesses']]

            use = 'use Missing, only: Local=>Remote\n'
            x, y, z = report(use + 'call Local()\nprint *, Local, Remote')
            for item in (x, y):
                self.assertEqual(item['name'], 'Local')
                self.assertEqual(item['resolution'], 'unavailable')
                self.assertEqual((item['module_name'], item['remote_name']), ('missing', 'remote'))
                self.assertNotIn('dependency_path', item)
            self.assertNotIn('resolution', z)
            wildcard, = report('use missing\nprint *, x')
            self.assertTrue(wildcard['incomplete_lookup'])
            self.assertNotIn('module_name', wildcard)
            for a, b in [(use, 'use other, only: Local\n'), ('use other, only: Local\n', use)]:
                conflict, = report(a + b + 'call Local()')
                self.assertEqual(conflict['resolution'], 'ambiguous')
                self.assertNotIn('module_name', conflict)
            component = report(use + 'print *, obj%Local')
            self.assertFalse(any('module_name' in a for a in component))
            facade = root / 'facade.f90'
            facade.write_text('module facade\n' + use + 'end module\n')
            client = 'use facade, only: go=>Local\ncall go()'
            provider = root / 'provider.f90'
            flags = ['--dependency', facade]
            call, = report(client, *flags)
            self.assertEqual((call['module_name'], call['remote_name']), ('missing', 'remote'))
            provider.write_text('module missing\nprivate\ncontains\nsubroutine remote\nend\nend module\n')
            flags.extend(['--dependency', provider])
            call, = report(client, *flags)
            self.assertEqual(call['resolution'], 'unverified')
            self.assertNotIn('module_name', call)
            provider.write_text(provider.read_text().replace('private', 'public'))
            self.assertEqual(report(client, *flags), [])

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
    def test_source_dependencies(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            lib = root / 'lib'
            lib.mkdir()
            kinds = lib / 'kinds.F90'
            kinds.write_text('module precision\ninteger, parameter :: wp=WIDTH\nend module\n')
            api = lib / 'api.f90'
            api.write_text('''module library
use precision, only: wp
implicit none
include 'fields.inc'
contains
subroutine work(x)
real(wp), intent(in) :: x
end subroutine
end module
''')
            (lib / 'fields.inc').write_text('real(wp) :: field(3)\n')
            client = root / 'app.f90'
            client.write_text('''program app
use library, only: run=>work, v=>field
print *, v(2)
call run(1.0_8)
end program
''')
            def tag(*args):
                out = subprocess.check_output([cli, 'tag', '--kind-values', '-DWIDTH=8', *args])
                return list(map(json.loads, out.splitlines()))

            baseline = tag(client, api, kinds)
            expected = [r for r in baseline if r['path'] == str(client)]
            self.assertEqual(expected[3]['argument_status'], 'valid')
            self.assertNotIn('argument_status', tag(client)[3])
            self.assertNotIn('dependency_path', expected[3])
            expected[3]['dependency_path'] = str(api)
            expr = expected[2]['expressions'][0]['tree']
            expr['nodes'][expr['root']-1]['dependency_path'] = str(api)
            alias = root / 'alias.f90'
            alias.symlink_to(api)
            self.assertEqual(tag(client, '--dependency', api, '--dependency='+str(kinds)), expected)
            self.assertEqual(tag('--dependency', lib, root, '--dependency', alias), expected)
            self.assertEqual(tag(client, '--dependency', lib, '--exclude', api), tag(client, '--dependency', kinds))
            self.assertEqual({r['path'] for r in tag(client, api, '--dependency', lib)}, {str(client), str(api)})
            summary = subprocess.check_output([cli, 'tag', '--dependencies', '--json', '-DWIDTH=8',
                                               '--dependency', lib, client])
            providers = {a['name']: a['dependency_path'] for r in map(json.loads, summary.splitlines())
                         for a in r['accesses'] if 'dependency_path' in a}
            self.assertEqual(providers, {'v': str(api), 'run': str(api)})
            query = subprocess.check_output([cli, 'calls', 'app', '--dependency', lib, '-DWIDTH=8', client], text=True)
            self.assertIn('library::work', query)
            self.assertIn(str(api), query)
            bridge = root / 'bridge.f90'
            bridge.write_text('module bridge\nuse library, only: start=>work, data=>field\nend module\n')
            client.write_text('program app\nuse bridge\nprint *, data(1)\ncall start(1.0_8)\nend program\n')
            linked = tag(client, '--dependency', lib, '--dependency', bridge)
            self.assertEqual(linked[3]['dependency_path'], str(api))
            self.assertEqual(linked[3]['argument_status'], 'valid')
            tree = linked[2]['expressions'][0]['tree']
            self.assertEqual(tree['nodes'][tree['root']-1]['dependency_path'], str(api))
            duplicate = root / 'duplicate.f90'
            duplicate.write_text(api.read_text())
            ambiguous = tag(client, '--dependency', lib, '--dependency', bridge, '--dependency', duplicate,
                            '-I' + str(lib))
            self.assertNotIn('dependency_path', ambiguous[3])
            self.assertNotIn('argument_status', ambiguous[3])
            empty = root / 'empty'
            empty.mkdir()
            binary = root / 'netcdf.mod'
            binary.write_bytes(b'not Fortran')
            unfinished = root / 'unfinished.f90'
            unfinished.write_text('module unfinished\ninteger :: n\n')
            for path in (empty, binary, unfinished, root / 'missing'):
                run = subprocess.run([cli, 'tag', client, '--dependency', path], capture_output=True)
                self.assertEqual(run.returncode, 2)
                self.assertIn(str(path).encode(), run.stderr)
                self.assertFalse(run.stdout)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
    def test_project_object_types(self):
        root = Path(__file__).resolve().parents[1] / 'imports'
        cmd = [os.environ['FLINT_NATIVE'], 'tag', '--types', '-L', '4']
        local = subprocess.check_output([*cmd, root / 'client.f90'], text=True)
        self.assertIn('add : unknown', local)
        project = subprocess.check_output([*cmd, root], text=True)
        self.assertIn('add : real(wp)', project)
        self.assertIn('reference[data] : real(wp)', project)
        self.assertIn('temp : real(wp) rank=1', project)

        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            fields = root / 'fields.f90'
            fields.write_text('''module fields
private
integer, parameter, public :: WP=8
real(WP), public :: a(3), b(2,2)
integer :: hidden
type, public :: box
integer :: n
end type
type(box), public :: obj
end module
module api
use fields, only: alias => a, b, wp, obj
end module
''')
            src = root / 'client.F90'
            src.write_text('''module host
integer :: x
contains
subroutine run
use api, only: x => alias, b, wp, obj
#include "local.inc"
print *, x, x(1), b(:,2), wp, obj
associate(y => x(2))
print *, y+1
end associate
block
logical :: x
print *, x
end block
end subroutine
subroutine sibling
print *, x
end subroutine
subroutine other
use fields
print *, a, hidden
end subroutine
end module
''')
            (root / 'local.inc').write_text('real(wp) :: z\n')

            def rows(*args):
                output = subprocess.check_output([*cmd[:3], '--cpp', '--json', *args])
                return {r['line']: [e['tree']['nodes'][e['tree']['root']-1]['type']
                                    for e in r['expressions']] for r in map(json.loads, output.splitlines())
                        if r['path'] == str(src)}

            data = rows(src, fields)
            self.assertEqual(data, rows(fields, src))
            self.assertEqual(data, rows(root))
            vector = {'category': 'real', 'kind': 'wp', 'rank': 1}
            scalar = dict(vector, rank=0)
            self.assertEqual(data[7][:3], [vector, scalar, vector])
            self.assertEqual(data[7][3]['category'], 'integer')
            self.assertEqual(data[7][4], {'category': 'derived', 'name': 'box', 'rank': 0})
            self.assertEqual(data[9], [scalar])
            self.assertEqual(rows(root, '-L', '9')[9], [scalar])
            self.assertEqual(data[13][0]['category'], 'logical')
            self.assertEqual(data[17][0]['category'], 'integer')
            self.assertEqual(data[21], [vector, {'category': 'unknown'}])
            for args in [(src,), (root, '--exclude', fields)]:
                self.assertEqual(rows(*args)[7][0], {'category': 'unknown'})
            (root / 'duplicate.f90').write_text('module api; integer :: alias; end module\n')
            self.assertEqual(rows(root)[7][0], {'category': 'unknown'})

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
    def test_project_component_types(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            provider = root / 'model.f90'
            provider.write_text('''module model
implicit none
integer, parameter :: wp = kind(1.d0)
type :: box
  private
  real(wp), public :: values(3)
  integer :: secret
end type
type :: field
  type(box) :: box
  logical, private :: flag
end type
type(field) :: shared
contains
subroutine inside
block
  print *, shared%box%secret, shared%flag
end block
end subroutine
end module
''')
            client = root / 'client.F90'
            client.write_text('''program client
use model, only: grid => field, shared
implicit none
#include "locals.inc"
integer :: values, secret
print *, g%box%values, g%box%values(2), g%box%values(1:2)
print *, shared%box%values(1)+1, many(:)%box%values(2)
print *, g%box%secret, shared%flag, g%missing
associate (b => g%box)
  print *, b%values(3)
end associate
end program
''')
            (root / 'locals.inc').write_text('type(grid) :: g, many(2)\n')
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--types', '--cpp', '--json']

            def rows(*args):
                return {(r['path'], r['line']): [e['tree'] for e in r['expressions']]
                        for r in map(json.loads, subprocess.check_output([*cmd, *args]).splitlines())
                        if r['expressions']}

            def types(path, line):
                return [t['nodes'][t['root']-1]['type'] for t in data[str(path), line]]

            data = rows(client, provider)
            self.assertEqual(data, rows(provider, client))
            vector = {'category': 'real', 'kind': 'wp', 'rank': 1}
            scalar = dict(vector, rank=0)
            self.assertEqual(types(client, 6), [vector, scalar, vector])
            self.assertEqual(types(client, 7), [scalar, vector])
            self.assertEqual(types(client, 8), [{'category': 'unknown'}]*3)
            self.assertEqual(types(client, 10), [scalar])
            self.assertEqual([t['category'] for t in types(provider, 17)], ['integer', 'logical'])
            self.assertEqual(rows(root, '-L', '10')[str(client), 10], data[str(client), 10])
            nodes = data[str(client), 6][1]['nodes']
            self.assertEqual([n['type']['name'] for n in nodes if 'name' in n.get('type', {})],
                             ['grid', 'box'])
            self.assertEqual(next(n['binding'] for n in nodes if n['kind'] == 'reference'), 'data')
            data = rows(client)
            self.assertEqual(types(client, 6), [{'category': 'unknown'}]*3)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
    def test_component_type_shadowing(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / 'model.f90').write_text('''module model
type :: point
  integer :: i
contains
  private
  procedure :: reset
end type
contains
subroutine reset(this)
class(point) :: this
this%i = 0
end subroutine
end module
''')
            (root / 'client.f90').write_text('''program demo
use model, only: point
type(point) :: outer
block
  type :: point
    real :: x
  end type
  type(point) :: inner
  print *, outer%i, inner%x
end block
end program
''')
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--types', '--compact', root]
            out = subprocess.check_output(cmd, text=True)
            self.assertIn('component : integer(outer : type(point), i : integer)', out)
            self.assertIn('component : real(inner : type(point), x : real)', out)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
    def test_import_environments(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = root / 'project.f90'
            src.write_text('''module first
integer, parameter :: wp=4
real(wp) :: a
end module
module second
integer, parameter :: wp=8
real(wp) :: b
end module
use first, only: a
use second, only: b
print *, a+b
associate (x => a)
block
use second, only: x => wp
print *, x
end block
print *, x
end associate
end
''')
            out = subprocess.check_output([os.environ['FLINT_NATIVE'], 'tag', '--types', '--json', root])
            rows = {r['line']: r['expressions'][0]['tree'] for r in map(json.loads, out.splitlines())
                    if r['line'] in (11, 15, 17)}
            nodes = {line: tree['nodes'][tree['root']-1] for line, tree in rows.items()}
            self.assertEqual(nodes[11]['type'], {'category': 'real', 'rank': 0})
            self.assertEqual(nodes[15]['type']['category'], 'integer')
            self.assertNotIn('associate_token', nodes[15])
            self.assertEqual(nodes[17]['type']['kind'], 'wp')
            self.assertIn('associate_token', nodes[17])

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
    def test_included_declaration_shadowing(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = root / 'm.F90'
            src.write_text('''module m
integer :: x
contains
subroutine run
#define DECL real(8)
#include "wrapper.h"
print *, x+1
associate (y => x)
#include "body.inc"
print *, y, [(x+i,i=1,3)]
end associate
end subroutine
subroutine sibling
print *, x+1
end subroutine
subroutine another
#undef DECL
#define DECL logical
#include "wrapper.h"
print *, x
end subroutine
end module
''')
            (root / 'wrapper.h').write_text('#include "local.inc"\n')
            local = root / 'local.inc'
            local.write_text('DECL :: x\ninteger :: i\n')
            (root / 'body.inc').write_text('print *, y\n')
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--cpp', '--json', src]

            def rows(*args):
                return {r['line']: r['expressions'] for r in
                        map(json.loads, subprocess.check_output([*cmd, *args]).splitlines())}

            def node(e):
                return e['tree']['nodes'][e['tree']['root']-1]

            typed = rows('--types')
            self.assertEqual(node(typed[7][0])['type'], {'category': 'real', 'kind': '8', 'rank': 0})
            self.assertEqual(node(typed[14][0])['type']['category'], 'integer')
            self.assertEqual(node(typed[20][0])['type']['category'], 'logical')
            self.assertEqual(node(typed[10][0])['associate_token'], typed[8][0]['associate_token'])
            self.assertEqual(node(typed[10][0])['type']['kind'], '8')
            self.assertEqual(rows('--types', '-L', '10')[10], typed[10])
            self.assertEqual(node(rows('--types', '--exclude', local)[7][0])['type']['category'], 'integer')
            plain = rows('--tree')
            for line, regions in typed.items():
                for e in regions:
                    for n in e['tree']['nodes']:
                        n.pop('type', None)
                        n.pop('associate_token', None)
                        if 'index_token' in n:
                            self.assertEqual(e['tokens'][n.pop('index_token')-e['first']], 'i')
                self.assertEqual(regions, plain[line])

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
    def test_fortran_include_types(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = root / 'main.f90'
            src.write_text("program main\ninclude 'local.inc'\nprint *, obj, obj%a(1), v(2)\nend\n")
            (root / 'local.inc').write_text(
                'type :: Box\nreal :: a(3)\nend type\ntype(Box) :: obj\ninteger :: v(2)\n')
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--types', '-L', '3', src]
            text = subprocess.check_output(cmd, text=True)
            self.assertIn('obj : type(Box)', text)
            self.assertIn('component : real', text)
            self.assertIn('reference[data] : integer', text)
            output = json.loads(subprocess.check_output([*cmd, '--json']))
            self.assertEqual(output['expressions'][0]['tree']['nodes'][0]['type']['name'], 'Box')

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
    def test_associate_scopes(self):
        source = '''program example
integer :: x, i
real(8) :: a(3)
outer: associate (X => a(i), y => x+1, v => a(1:3))
  print *, x, y, v(i)
  associate (x => x+1.0_8)
    print *, x
    block
      logical :: x
      print *, x
    end block
    print *, x
  end associate
  print *, x
end associate outer
print *, x
associate (x => missing(i))
  print *, x+1
end associate
associate (x => coarray[1])
  print *, x
end associate
end program
'''
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'alias.f90')
            path.write_text(source)
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--types', path]
            def rows(*options):
                lines = subprocess.check_output([*cmd, '--json', *options]).splitlines()
                return {r['line']: r['expressions'] for r in map(json.loads, lines)}
            def root(e):
                return e['tree']['nodes'][e['tree']['root']-1]
            data = rows()
            x, y, v = data[4]
            self.assertEqual([e['associate_name'] for e in data[4]], ['X', 'y', 'v'])
            self.assertEqual(x['tokens'], ['a', '(', 'i', ')'])
            self.assertEqual(root(y)['type']['category'], 'integer')
            self.assertEqual(root(v)['type']['rank'], 1)
            self.assertEqual(root(data[5][2])['type'], {'category': 'real', 'kind': '8', 'rank': 0})
            self.assertEqual(root(data[5][2])['binding'], 'data')
            self.assertEqual(root(data[5][0])['associate_token'], x['associate_token'])
            inner = data[6][0]
            self.assertEqual(inner['tree']['nodes'][0]['associate_token'], x['associate_token'])
            for line in [7, 12]:
                self.assertEqual(root(data[line][0])['associate_token'], inner['associate_token'])
            self.assertEqual(rows('-L', '12')[12], data[12])
            self.assertEqual(root(data[10][0])['type']['category'], 'logical')
            self.assertNotIn('associate_token', root(data[10][0]))
            self.assertEqual(root(data[14][0])['associate_token'], x['associate_token'])
            self.assertEqual(root(data[16][0])['type']['category'], 'integer')
            self.assertNotIn('associate_token', root(data[16][0]))
            self.assertEqual(root(data[18][0])['type']['category'], 'unknown')
            self.assertEqual(root(data[20][0])['kind'], 'coindexed')
            self.assertEqual(root(data[21][0])['type']['category'], 'unknown')
            self.assertEqual(root(data[21][0])['associate_token'], data[20][0]['associate_token'])
            self.assertEqual(path.read_text(), source)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
    def test_use_and_import_visibility(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / 'provider.f90').write_text('''module provider
real :: exported
integer, parameter :: extent=3
end module
''')
            path = root / 'client.f90'
            path.write_text('''module host
use, non_intrinsic :: provider, only: via => exported
integer :: x, y, operator, formatted
interface
subroutine isolated(a)
integer :: a(x)
end subroutine
subroutine named(a,b)
import :: x
integer :: a(x), b(y)
end subroutine
module subroutine inherited(a)
integer :: a(y)
end subroutine
end interface
contains
subroutine inner()
import, only: X
import, only: via
print *,x,y,via
end subroutine
subroutine hidden()
import, none
print *,x,y,via
end subroutine
subroutine full()
import, all
print *,x,y,via
end subroutine
subroutine generics()
use ops, only: operator(+), read(formatted), operator(.op.)=>operator(.other.)
print *,operator,formatted
end subroutine
end module
module callbacks
use provider, only: extent
abstract interface
subroutine allowed(a)
import :: extent
real :: a(extent)
end subroutine
subroutine excluded(b)
real :: b(extent)
end subroutine
end interface
end module
''')
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--types', '--grammar', '--json']
            for source, via in [(path, 'unknown'), (root, 'real')]:
                rows = {r['line']: r for r in map(json.loads, subprocess.check_output(
                    [*cmd, source]).splitlines()) if r['path'] == str(path)}

                def categories(line):
                    return [e['tree']['nodes'][e['tree']['root']-1]['type']['category']
                            for e in rows[line]['expressions']]

                self.assertEqual(categories(6), ['unknown'])
                self.assertEqual(categories(10), ['integer', 'unknown'])
                self.assertEqual(categories(13), ['integer'])
                self.assertEqual(categories(20), ['integer', 'unknown', via])
                self.assertEqual(categories(24), ['unknown'] * 3)
                self.assertEqual(categories(28), ['integer', 'integer', via])
                self.assertEqual(categories(32), ['integer', 'integer'])
                self.assertEqual(categories(40), ['integer' if source == root else 'unknown'])
                self.assertEqual(categories(43), ['unknown'])
                for line in (9, 18, 19, 23, 27):
                    self.assertEqual(rows[line]['grammar']['rule'], 870)
                    self.assertTrue(rows[line]['grammar']['complete'])
                self.assertEqual([p.get('rule') for p in rows[31]['grammar']['parts']],
                                 [None, None, 1508, 1509, 1411, 1414, 1415])

            path.write_text('''subroutine probe()
use :: m, only:
use m, only => original
use m, only: broken =>
use, intrinsic m
import
import, only:
import, none, extra
import ::
end
''')
            rows = list(map(json.loads, subprocess.check_output([*cmd, path]).splitlines()))
            self.assertEqual([r['grammar']['complete'] for r in rows[1:-1]],
                             [True, True, False, False, True, False, False, False])

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
    def test_associate_diagnostic(self):
        source = '''integer :: i
real :: x
associate(i => x, x => i)
  print *, i+i+i
  print *, x+x+x
end associate
associate(x => missing())
  print *, x+x+x
end associate
print *, x+x+x
end
'''
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'sums.f90')
            path.write_text(source)
            result = subprocess.run([os.environ['FLINT_NATIVE'], 'format', '--only',
                                     'real-addition-parentheses', path], text=True,
                                    stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
            self.assertEqual(result.returncode, 1, result.stdout)
            self.assertEqual([int(line.split(':')[1]) for line in result.stdout.splitlines()
                              if 'real-addition-parentheses:' in line], [4, 10])

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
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

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_native_tag(self):
        fixtures = HERE.parent / 'tests/fixtures'
        expected = subprocess.check_output([sys.executable, '-m', 'flint', 'tag', fixtures], cwd=HERE.parent)
        actual = subprocess.check_output([os.environ['FLINT_NATIVE'], 'tag', '--cpp', fixtures])
        self.assertEqual(actual, expected)
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / 'middle').mkdir()
            for file in ('z.f90', 'middle/b.f90', 'a.f90'):
                (root / file).write_text(f'module {Path(file).stem}\nend module\n')
            for cli in ([sys.executable, '-m', 'flint'], [os.environ['FLINT_NATIVE']]):
                result = subprocess.check_output([*cli, 'tag', root], cwd=HERE.parent, text=True)
                self.assertEqual([line for line in result.splitlines() if line.startswith('M│ module ')],
                                 ['M│ module a', 'M│ module b', 'M│ module z'])
            path = Path(tmp, 'continued.f90')
            path.write_text('x = 1 + &\n  2; y = x\n')
            actual = subprocess.check_output([os.environ['FLINT_NATIVE'], 'tag', path], text=True)
            self.assertEqual(actual, 'E│ x = 1 + &\n │   2\nE│ ; y = x\n')

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_native_case_and_punctuation(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'mixed.F90')
            name = 'Module_State_A_Long_Name'
            path.write_text(f'MoDuLe {name}\nInTeGeR, PaRaMeTeR :: I(2) = [1,2]\n'
                            f'EnD MoDuLe {name}\n')
            cli = os.environ['FLINT_NATIVE']
            rows = subprocess.check_output([cli, 'tag', '--json', path])
            header, declaration, end = map(json.loads, rows.splitlines())
            self.assertEqual((header['name'], declaration['tag'], end['tag']), (name, 'D', 'M'))
            hits = subprocess.check_output([cli, 'find', name.swapcase(), '--json', path])
            self.assertEqual([json.loads(line)['name'] for line in hits.splitlines()], [name, name])

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_declaration_spans(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'types.F90')
            path.write_bytes(b"""module m
type, public :: state
  real(kind=dp), dimension(2,3) :: a = reshape([1,2,3,4,5,6], [2,3]), b
  procedure(iface), pointer, nopass :: run => null()
end type state
contains
pure integer function f(i)
  integer i
  character*8 :: str, names(3)*10
  real(i)%x = i; do = 1
  outer: do j=1,i
    call run(j)
  end do outer
end function
end module""".replace(b'\n', b'\r\n'))
            data = path.read_bytes()
            lines = subprocess.check_output([os.environ['FLINT_NATIVE'], 'tag', '--json', path])
            records = list(map(json.loads, lines.splitlines()))

            def text(span):
                return data[slice(*span)].decode()

            self.assertEqual(''.join(r['tag'] for r in records), 'MTDDTMFDDEECeCFM')
            self.assertEqual(records[1]['name'], 'state')
            self.assertEqual(records[1]['closing'], 5)
            self.assertEqual(records[2]['scope'], 2)
            self.assertEqual(records[7]['scope'], 7)
            self.assertEqual(records[10]['line'], 10)
            self.assertEqual(records[10]['kind'], 'assignment')
            self.assertEqual(text(records[2]['type']), 'real(kind=dp)')
            self.assertEqual(list(map(text, records[2]['attributes'])), ['dimension(2,3)'])
            a, b = records[2]['entities']
            self.assertEqual(text(a['initialization']), '= reshape([1,2,3,4,5,6], [2,3])')
            self.assertEqual(text(b['span']), 'b')
            self.assertEqual(text(records[3]['entities'][0]['initialization']), '=> null()')
            self.assertEqual(text(records[8]['entities'][1]['span']), 'names(3)*10')

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_semantic_macro_tokens(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            path = root / 'macros.F90'
            (root / 'inner.h').write_text('#define SZI_(G) G%isd:G%ied\n')
            (root / 'outer.h').write_text('#include "inner.h"\n#define ALLOC_(x) allocate(x)\n')
            data = b'''#include "outer.h"
#define DECL(n) real :: n(SZI_(G))
#define PAIR(a,b) a+b
#define ALIAS PAIR
#define TARGET() ALIAS
#define ERASE(x)
#define N 3
#define SIZE N
#define DOUBLE(x) (x+x)
#define SELF(x) SELF(x)
#define A B
#define B A
DECL(h)
ALLOC_(h(SZI_(G)))
x = TARGET()(f(1, 2), & ! comment
             & g("a,b"))
y = DOUBLE(DOUBLE(SIZE))
z = SELF(A)
ERASE(call_me())
print *, "N", n, N
#undef N
#define N 5
y = SIZE
'''.replace(b'\n', b'\r\n')
            path.write_bytes(data)
            out = subprocess.check_output([cli, 'tag', '--cpp', '--json', path])
            rows = list(map(json.loads, out.splitlines()))
            self.assertEqual(rows[0]['entities'], [{'name': 'h', 'span': rows[0]['span']}])
            self.assertEqual(data[slice(*rows[0]['type'])], b'DECL(h)')
            replacements = [r['expansions'][0]['tokens'] for r in rows]
            self.assertEqual([''.join(tokens) for tokens in replacements], [
                'real::h(G%isd:G%ied)', 'allocate(h(G%isd:G%ied))',
                'f(1,2)+g("a,b")', '((3+3)+(3+3))', 'SELF(A)', '', '3', '5'])
            self.assertEqual(replacements[2][-2], '"a,b"')
            self.assertEqual(rows[5]['kind'], 'empty')
            self.assertEqual(len(rows[6]['expansions']), 1)
            self.assertEqual(data[slice(*rows[2]['expansions'][0]['span'])],
                             b'TARGET()(f(1, 2), & ! comment\r\n             & g("a,b"))')
            raw = subprocess.check_output([cli, 'tag', '--json', path])
            self.assertNotIn(b'"expansions"', raw)
            self.assertEqual(subprocess.run([cli, 'find', 'isd', '--cpp', path],
                                            capture_output=True).returncode, 1)
            self.assertEqual(path.read_bytes(), data)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_cpp_source_modes(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            driver = Path(tmp, 'driver.F90')
            header = Path(tmp, 'template.inc')
            driver.write_text('#define T Int\n#include "template.inc"\n')
            header.write_text('''#ifdef TRAD
#define ID(a) a
#define CAT(a,b) ID(a)b
#define CAT3(a,b,c) CAT(a,b)c
#else
#define RAW(a,b) a ## b
#define CAT(a,b) RAW(a,b)
#define CAT3(a,b,c) CAT(CAT(a,b),c)
#endif
module CAT3(Vector,T,Module)
integer :: CAT(field,T)
end module
''')
            def run(*args):
                return list(map(json.loads, subprocess.check_output(
                    [cli, 'tag', '--expanded', '--json', *args, driver]).splitlines()))
            trad = run('--cpp-mode=traditional', '-DTRAD')
            self.assertEqual(trad, run('--cpp-mode', 'paste'))
            self.assertEqual(trad[0], dict(driver=str(driver), path=str(header), line=10,
                                           statement=1, kind='module', tokens=['module','VectorIntModule']))
            self.assertEqual(trad[1]['tokens'], ['integer','::','fieldInt'])
            self.assertEqual(run('-DTRAD')[0]['tokens'], ['module','Vector','Int','Module'])
            driver.write_text('''#define T Int
#define RAW(a,b) a##b
#define WRAP(a,b) RAW(a,b)
#define THREE(a,b,c) a##b##c
#define fieldInt resolved
#define OBJ foo ## 2
print *, RAW(field,T), WRAP(field,T), THREE(x,,z), RAW(,y), RAW(z,), OBJ
print *, "a" // "b"
''')
            rows = run('--cpp-mode=paste')
            self.assertEqual(rows[0]['tokens'][3::2], ['fieldT','resolved','xz','y','z','foo2'])
            self.assertEqual(rows[1]['tokens'][-3:], ['"a"','//','"b"'])
            for body in ['a ##', '## a', 'a ## ## b', 'a ## +', 'a ## "s"']:
                driver.write_text(f'#define BAD(a,b) {body}\ninteger :: BAD(x,y)\n')
                with self.assertRaises(subprocess.CalledProcessError, msg=body):
                    run('--cpp-mode=paste')

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_macro_generated_documentation(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            source = root / 'demo.F90'
            header = root / 'decls.h'
            header.write_text('#define NAME from_header\nDECLARE(NAME)\n#undef NAME\n')
            source.write_text('''#define MODULE_NAME Demo
#define DECLARE(x) integer :: x
#define ROUTINE(x) subroutine x(i)
#define DO_WORK(x) call work(x)
module MODULE_NAME
#include "decls.h"
contains
ROUTINE(run)
DECLARE(i) !< Number of steps.
DO_WORK(i)
end subroutine
ROUTINE(work)
DECLARE(i)
end subroutine
end module
''')
            result = subprocess.run([cli, 'check-docs', '--arguments', source], capture_output=True, text=True)
            self.assertEqual(result.returncode, 1)
            self.assertEqual(result.stdout.splitlines(), [
                f'{header}:2: missing-documentation: variable Demo::from_header',
                f'{source}:13: missing-documentation: argument Demo::work::i'])
            subprocess.run([cli, 'gendoc', source, '-o', root / 'docs'], check=True)
            page = (root / 'docs/demo.rst').read_text()
            self.assertIn('subroutine run(i)', page)
            self.assertIn('**i** :: Number of steps.', page)
            self.assertIn('Calls into\n     `work <flint-demo-1work_>`__', page)
            self.assertIn('Called by', page)
            source.write_text('''#define DECL(x) integer :: x
module m
DECL( & ! ordinary
  & a &
  & ) !< Documented.
DECL( & !< Internal only
  b)
end module
''')
            result = subprocess.run([cli, 'check-docs', source], capture_output=True, text=True)
            self.assertEqual(result.stdout.splitlines(), [f'{source}:6: missing-documentation: variable m::b'])

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_invalid_source_macros(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'bad.F90')
            for definition, use in [('PAIR(a,b) a+b', 'PAIR(1)'), ('PAIR(a,b) a+b', 'PAIR(1,2'),
                                    ('NAME(x) prefix ## x', 'NAME(a)')]:
                path.write_text(f'#define {definition}\nx = {use}\n')
                result = subprocess.run([os.environ['FLINT_NATIVE'], 'tag', '--cpp', path],
                                        capture_output=True, text=True)
                self.assertEqual(result.returncode, 2, result)
                self.assertIn(definition.split('(')[0], result.stderr)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_tag_attribute_history(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'attrs.F90')
            Path(tmp, 'opts.h').write_text('#define ATTR ,allocatable\n')
            path.write_text('#include "opts.h"\nreal ATTR :: a(:)\n#undef ATTR\n'
                            '#define ATTR\nreal ATTR :: b\n#undef ATTR\nreal ATTR :: c\n'
                            'integer :: broken(3], x\nprocedure(cb) :: fn => null()\n')
            out = subprocess.check_output([os.environ['FLINT_NATIVE'], 'tag', '--cpp', '--json', path])
            records = list(map(json.loads, out.splitlines()))
            self.assertEqual([r['tag'] for r in records], ['D', 'D', 'X', 'X', 'X'])
            self.assertEqual(path.read_bytes()[slice(*records[0]['attributes'][0])], b'ATTR')
            self.assertEqual(records[1]['attributes'], [])

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_format_toml(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            config = root / 'flint.toml'
            source = root / 'demo.f90'
            ignored = root / 'café🌊.f90'
            data = 'subroutine demo\n  x  =  max(a,b)\nend subroutine\n'
            ignored.write_text(data)
            cmd = [os.environ['FLINT_NATIVE'], 'format', '.', '--write']
            for settings in (
                r''' "for\u006Dat" = { 'assignment-spacing'.strict = true, indentation = {width = 0b1_0}, '''
                r'''callable-comma-spacing = {excluded-functions = ["MAX"]}, exclude = ["caf\u00E9\U0001F30A.f90"] }''',
                '''[format.'indentation']
width = +2
continuation-width = 0xA_B
declaration-continuation-width = 0o10
[format]
rules = ["""assignment-\\
           spacing""", 'indentation',]
exclude = [\'\'\'
café🌊.f90\'\'\']
"assignment-spacing".strict = true''',
            ):
                source.write_text(data)
                config.write_bytes(settings.replace('\n', '\r\n').encode())
                result = subprocess.run(cmd, cwd=root, capture_output=True)
                self.assertEqual(result.returncode, 0, result)
                self.assertEqual(source.read_text(), data.replace('  =  ', ' = '))
                self.assertEqual(ignored.read_text(), data)
            for invalid in (
                'format = { rules = [], }', 'format = {}\n[format.indentation]',
                'format.indentation = {}\nformat.indentation.width = 2',
                'format.rules = []\n[format]', 'format.rules = []\nformat."rules" = []',
                '"format.rules" = []', 'format."rules " = []',
                r'format.exclude = ["\uD800"]', r'format.exclude = ["\U00110000"]',
                'format.exclude = ["""unterminated"]', 'format.exclude = ["a\rb"]',
                *('format.indentation.width = ' + v for v in ('+01', '0x', '0b2', '1__2', '2_', '1.0')),
                b'# invalid UTF-8: \xed\xa0\x80',
            ):
                config.write_bytes(invalid if isinstance(invalid, bytes) else invalid.encode())
                result = subprocess.run(cmd, cwd=root, capture_output=True)
                self.assertEqual(result.returncode, 2, (invalid, result))
                self.assertEqual(ignored.read_text(), data)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_format_project_policy(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = root / 'src'
            src.mkdir()
            config = root / 'flint.toml'
            config.write_text('''[format]
rules = ["assignment-spacing", "operator-spacing",
         'callable-comma-spacing', # keep the alignment of operators
]
exclude = ["src/ignored.f90"]
[format.assignment-spacing]
strict = true
do-controls = true
[format.callable-comma-spacing]
excluded-functions = ["MAX"]
''')
            data = 'subroutine demo\n  x  =  a  +  max(b,c)\nend\n'
            source = src / 'example.f90'
            ignored = src / 'ignored.f90'
            for f in (source, ignored):
                f.write_text(data)
            cmd = [os.environ['FLINT_NATIVE'], 'format', '.', '--write']
            subprocess.run([*cmd, '--no-strict'], cwd=src, check=True, capture_output=True)
            self.assertEqual(source.read_text(), data)
            subprocess.run(cmd, cwd=src, check=True, capture_output=True)
            self.assertEqual(source.read_text(), data.replace('  =  ', ' = '))
            self.assertEqual(ignored.read_text(), data)
            (src / 'flint.toml').write_text('[format]\nrules=[]\n')
            subprocess.run(cmd, cwd=src, check=True, capture_output=True)
            self.assertEqual(ignored.read_text(), data)
            subprocess.run([*cmd, '--config', config, '--exclude', source, '--exclude-function', 'min',
                            '--only', 'callable-comma-spacing'], cwd=src, check=True, capture_output=True)
            self.assertEqual(ignored.read_text(), data.replace('b,c', 'b, c'))
            for invalid in ('[bad]', '[format]\nrules=["missing"]', '[format]\nexclude=[1]',
                            '[format.indentation]\nwidth=0', '[format.indentation]\nwidth=true',
                            '[format]\nrules=[]\nrules=[]', '[format]\nexclude=["unfinished"'):
                config.write_text(invalid)
                result = subprocess.run([*cmd, '--config', config], cwd=src, capture_output=True, text=True)
                self.assertEqual(result.returncode, 2, result)
                self.assertIn(str(config), result.stderr)
                self.assertEqual(ignored.read_text(), data.replace('b,c', 'b, c'))

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_ordered_diagnostic_batches(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            paths = []
            expected = bytearray()
            for i in range(7):
                path = root / f'unit{i}.f90'
                paths.append(path)
                # Exercise batch boundaries, a record larger than a batch,
                # and workers that produce no findings.
                lines = [f'subroutine s{i}', '    real a,b,c']
                if i % 2 == 0:
                    for j in range(320):
                        code = ' a = b !' + ('x' * 40000 if j == 9 and i == 2 else ' note  ')
                        lines.append(code)
                        expected.extend(f'{path}:{len(lines)}: indentation: expected 4 spaces, found 1\n'
                                        f'  {code}\n'.encode())
                    lines.extend(['    a = a + &', '            b + c'])
                    expected.extend(f'{path}:{len(lines)-1}: real-addition-parentheses: 3 terms in an '
                                    'unparenthesized real addition chain\n  a = a + & b + c\n'.encode())
                path.write_bytes(('\r\n'.join([*lines, 'end']) + '\r\n').encode())
            args = [os.environ['FLINT_NATIVE'], 'format', '--only',
                    'indentation,real-addition-parentheses', *paths]
            for workers, extra in [('1', []), ('4', ['--diff'])]:
                result = subprocess.run([*args, *extra], capture_output=True,
                                        env={**os.environ, 'OMP_NUM_THREADS': workers})
                self.assertEqual(result.returncode, 1)
                self.assertEqual(result.stderr if extra else result.stdout, bytes(expected))
                self.assertEqual(result.stdout if extra else result.stderr, b'')

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_format_diagnostics(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            config = root / 'style.toml'
            config.write_text('''[format]
rules = ["indentation", "real-addition-parentheses"]
[format.indentation]
width = 2
continuation-width = 5
declaration-continuation-width = 3
''')
            source = root / 'demo.F90'
            data = b'''module demo
type :: item
  real :: val
end type
real :: a, b, c
contains
subroutine work()
  type(item) :: obj
  integer :: &
     j, k, n
  if (j > 0) &
    call consume(obj%val + a + b, j + k + n, (a + b) + c)
  if (j > 0) then
   n = 1
    call consume( &
      ! comment
      a + b + c)
  endif
#if 0
bad=a+b+c
#endif
end subroutine
subroutine shadow()
  integer :: a,b,c
  print *, a+b+c
end subroutine
end module
'''.replace(b'\n', b'\r\n')
            source.write_bytes(data)
            args = ['format', source, '--config', config, '--write']
            for extra in ([], ['--strict']):
                expected = subprocess.run([sys.executable, '-m', 'flint', *args, *extra], cwd=HERE.parent,
                                          capture_output=True, text=True)
                native = subprocess.run([os.environ['FLINT_NATIVE'], *args, '--cpp', *extra],
                                        capture_output=True, text=True)
                self.assertEqual(expected.returncode, 1, expected.stderr)
                self.assertEqual(native.returncode, 1, native.stderr)
                self.assertEqual(native.stdout, expected.stdout)
                self.assertEqual(native.stdout.count('real-addition-parentheses:'), 2)
                self.assertEqual(source.read_bytes(), data)
            result = subprocess.run([os.environ['FLINT_NATIVE'], *args, '--cpp', '--only',
                                     'real-addition-parentheses,operator-spacing'], capture_output=True)
            self.assertEqual(result.returncode, 1)
            self.assertEqual(source.read_bytes(), data.replace(b'print *, a+b+c', b'print *, a + b + c'))

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_keyword_assignments_share_statement_classification(self):
        source = '''program demo
integer :: data, format(2), do, real, i
data i /1/
100 format(i3)
data=1
200 format(i)=data+2
do=3
real=do+1
outer: do i=1,2
    print 100, format(i)
end do outer
end
'''
        expected = source.replace('data=1', 'data = 1').replace('format(i)=data+2', 'format(i) = data + 2')
        expected = expected.replace('do=3', 'do = 3').replace('real=do+1', 'real = do + 1')
        with tempfile.TemporaryDirectory() as tmp:
            cli = os.environ['FLINT_NATIVE']
            path = Path(tmp, 'demo.f90')
            path.write_text(source)
            rows = list(map(json.loads, subprocess.check_output([cli, 'tag', '--json', path]).splitlines()))
            self.assertEqual([r['kind'] for r in rows[2:9]], ['data', 'format'] + ['assignment']*4 + ['do'])
            cmd = [cli, 'format', '--only', 'assignment-spacing,operator-spacing', path]
            subprocess.run([*cmd, '--write'], check=True, capture_output=True)
            self.assertEqual(path.read_text(), expected)
            subprocess.run(cmd, check=True, capture_output=True)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_split_tokens_keep_physical_locations(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'split.f90')
            source = (b'subrou&\n&tine de&\n&mo()\n'
                      b're&\n&al :: A& ! keep\n! between fragments\n\n  &rr&\n&ay(2,2)\n'
                      b'integer &\n  &i\n'
                      b'i=1\n'
                      b'Ar&\n&ray(i,2)=1.0&\n&e-3\n'
                      b'if (i.e&\n&q.1) pr&\n&i&\n&nt *, array(1,2),max(1,2)\n'
                      b'end subroutine\n')
            for eol in (b'\n', b'\r\n'):
                original = source.replace(b'\n', eol)
                path.write_bytes(original)
                rows = list(map(json.loads, subprocess.check_output([cli, 'tag', '--json', path]).splitlines()))
                self.assertEqual(rows[0]['name'], 'demo')
                self.assertEqual(original[slice(*rows[1]['type'])], b're&' + eol + b'&al')
                entity, = rows[1]['entities']
                self.assertEqual(entity['name'], 'Array')
                self.assertEqual(original[slice(*entity['span'])],
                                 b'A& ! keep\n! between fragments\n\n  &rr&\n&ay(2,2)'.replace(b'\n', eol))
                self.assertEqual(rows[2]['entities'][0]['name'], 'i')
                self.assertIn(b'subroutine demo', subprocess.check_output([cli, 'outline', path]))
                hits = subprocess.check_output([cli, 'find', 'array', '--json', path]).splitlines()
                self.assertEqual([(h['name'], h['line']) for h in map(json.loads, hits)],
                                 [('Array', 5), ('Array', 13), ('array', 19)])
                self.assertEqual(subprocess.run([cli, 'find', 'rr', path], capture_output=True).returncode, 1)
                cmd = [cli, 'format', '--only', 'assignment-spacing,operator-spacing,callable-comma-spacing', path]
                subprocess.run([*cmd, '--write'], check=True, capture_output=True)
                expected = original.replace(b'i=1', b'i = 1').replace(b')=1.', b') = 1.')
                expected = expected.replace(b'i.e&', b'i .e&').replace(b'&q.1', b'&q. 1')
                self.assertEqual(path.read_bytes(), expected.replace(b'max(1,2)', b'max(1, 2)'))
                subprocess.run(cmd, check=True, capture_output=True)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_preprocess_before_joining_names(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp, 'split.F90')
            src.write_text('#define VAL 8\n#define PRE longer\ninteger :: VA&\n&L,PRE&\n&fix\nend\n')
            rows = subprocess.check_output([os.environ['FLINT_NATIVE'], 'tag', '--cpp', '--json', src])
            decl = json.loads(rows.splitlines()[0])
            self.assertEqual([e['name'] for e in decl['entities']], ['VAL', 'longerfix'])
            self.assertEqual(src.read_bytes()[slice(*decl['expansions'][0]['span'])], b'PRE&\n&fix')

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_expansion_order_does_not_choose_a_binding(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'order.F90')
            for body in ('box%X + X', 'X + box%X'):
                text = f'''#define BOTH(X) {body}
#define DUP(X) X+X
#define IGNORE(X) 0
module api
type t
real :: f(2,2), g(2,2)
end type
real :: f(2,2)
contains
real function g(i,j)
integer :: i,j
g=i+j
end
end module
subroutine run(box)
use api
type(t) :: box
print *, BOTH(f(1,2)), BOTH(g(1,2)), DUP(f(1,2)), DUP(g(1,2))
print *, IGNORE(g(1,2)), DUP(missing(3,4)), g(5,6)
end
'''
                path.write_text(text)
                subprocess.run([os.environ['FLINT_NATIVE'], 'format', '--cpp', '--only',
                                'callable-comma-spacing', '--write', path], check=True, capture_output=True)
                self.assertEqual(path.read_text(), text.replace('DUP(g(1,2))', 'DUP(g(1, 2))')
                                 .replace('g(5,6)', 'g(5, 6)'))

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_initializer_and_function_bindings(self):
        with tempfile.TemporaryDirectory() as tmp:
            api = Path(tmp, 'api.f90')
            src = Path(tmp, 'run.f90')
            api.write_text('''module api
real, parameter :: x=1., y=2., z=3.
contains
pure real function if(i,j)
integer, intent(in) :: i,j
if=i+j
end
end module
''')
            src.write_text('''subroutine run
use api
real, parameter :: w=x+y+z
real, external :: f
real g
external g
integer, external :: h
print *, x+y+z
print *, f(1,2)+x+y
print *, g(1,2)+x+y
print *, if(1,2)+x+y
print *, h(1,2)+1+2
if (x>0) print *, if(3,4)
end
''')
            for files in ([api, src], [src, api]):
                result = subprocess.run([os.environ['FLINT_NATIVE'], 'format', '--diff', '--only',
                                         'callable-comma-spacing,real-addition-parentheses', *files],
                                        capture_output=True, text=True)
                self.assertEqual(result.returncode, 1, result.stderr)
                self.assertEqual([int(line.split(':')[1]) for line in result.stderr.splitlines()
                                  if 'real-addition-parentheses:' in line], [3, 8, 9, 10, 11])
                self.assertIn('+print *, if(1, 2)+x+y', result.stdout)
                self.assertIn('+if (x>0) print *, if(3, 4)', result.stdout)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_macro_history_in_block_headers(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            path = root / 'history.F90'
            (root / 'outer.h').write_text('DECL(FIELD)\n#include "nested.h"\nDECL(FIELD)\n')
            (root / 'nested.h').write_text('#undef FIELD\n#define FIELD b\n')
            definitions = ''.join(f'#define VALUE{i} {i}\n' for i in range(160))
            changes = ''.join(f'#undef VALUE{i}\n' for i in range(0, 160, 3))
            text = definitions + changes + '''#define FIELD a
#define DECL(n) real :: n(2,2)
#define SHOW FIELD
subroutine run
real, external :: a,b
block
#include "outer.h"
#if VALUE1 == 1 && VALUE158 == 158 && !defined(VALUE3)
print *, a(1,2), b(1,2), SHOW(1,2)
#endif
end block
print *, a(3,4), b(3,4)
end
'''
            path.write_text(text)
            cli = os.environ['FLINT_NATIVE']
            rows = list(map(json.loads, subprocess.check_output([cli, 'tag', '--cpp', '--json', path]).splitlines()))
            self.assertEqual(rows[3]['expansions'][0]['tokens'], ['b'])
            subprocess.run([cli, 'format', '--cpp', '--only', 'callable-comma-spacing', '--write', path],
                           check=True, capture_output=True)
            self.assertEqual(path.read_text(), text.replace('(3,4)', '(3, 4)'))

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_reincluded_header_versions(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            path = root / 'many.F90'
            # The child is indexed before the parent. The parent's first
            # declaration must still see the pre-include definition.
            (root / 'outer.h').write_text('DECL(ALIAS)\n#include "child.h"\nDECL(ALIAS)\n')
            (root / 'child.h').write_text('DECL(field)\n#undef FIELD\n#define FIELD AFTER\n')
            text = '#define ALIAS FIELD\n#define DECL(n) real :: n(2,2)\nsubroutine run\n'
            for i in range(80):
                text += (f'#define FIELD a{i}\n#define field b{i}\n#define AFTER c{i}\n'
                         '#include "outer.h"\n#undef FIELD\n#undef field\n#undef AFTER\n')
            text += 'real, external :: FIELD\n'
            for i in range(80):
                text += f'print *, a{i}(1,2), b{i}(1,2), c{i}(1,2)\n'
            text += 'print *, FIELD(3,4)\nend\n'
            path.write_text(text)
            subprocess.run([os.environ['FLINT_NATIVE'], 'format', '--cpp', '--only',
                            'callable-comma-spacing', '--write', path], check=True, capture_output=True)
            self.assertEqual(path.read_text(), text.replace('(3,4)', '(3, 4)'))

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_quoted_macro_arguments(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp, 'quoted.F90')
            original = ('#define STR(x) "x"\n#define F(x) STR(x)\nprogram demo\n'
                        'print *, F(max(1,2)), STR(1==2), STR(key = val), max(3,4)\nend\n')
            src.write_text(original)
            def run():
                subprocess.run([*compiler(), src, '-o', 'demo'], cwd=tmp, check=True)
                return subprocess.check_output(['./demo'], cwd=tmp)
            before = run()
            rows = subprocess.check_output([os.environ['FLINT_NATIVE'], 'tag', '--cpp', '--json', src])
            sites = json.loads(rows.splitlines()[1])['expansions']
            self.assertEqual([s.get('opaque') for s in sites], [True, True, True])
            for flags in ([], ['--cpp']):
                for rule in ('callable-comma-spacing', 'operator-spacing', 'assignment-spacing'):
                    src.write_text(original)
                    subprocess.run([os.environ['FLINT_NATIVE'], 'format', *flags, '--only', rule,
                                    '--write', '--diff', src], check=True, capture_output=True)
                    expected = original.replace('max(3,4)', 'max(3, 4)') if rule == 'callable-comma-spacing' else original
                    self.assertEqual(src.read_text(), expected)
                    if rule == 'callable-comma-spacing':
                        self.assertEqual(run(), before)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_split_tokens_with_expansion(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'split.F90')
            data = (b'#define DECL(x) real :: x\n#define VALUE 2\n#define ID(x) x\n'
                    b'DECL(va&\n&lue1)\nreal :: va&\n&lue2\n'
                    b'val&\n&ue2=VALUE\nprint *, ID(1.0&\n&e-3), ID("ab&\n& cd")\nend\n')
            path.write_bytes(data)
            cmd = [cli, 'tag', '--json', '--cpp', path]
            rows = list(map(json.loads, subprocess.check_output(cmd).splitlines()))
            self.assertEqual(rows[0]['entities'][0]['name'], 'value1')
            self.assertEqual(data[slice(*rows[0]['entities'][0]['span'])], b'DECL(va&\n&lue1)')
            self.assertEqual(data[slice(*rows[1]['entities'][0]['span'])], b'va&\n&lue2')
            self.assertEqual(data[slice(*rows[2]['expansions'][0]['span'])], b'VALUE')
            self.assertEqual(rows[2]['kind'], 'assignment')
            self.assertEqual([e['tokens'] for e in rows[3]['expansions']], [['1.0e-3'], ['"ab cd"']])
            self.assertEqual(path.read_bytes(), data)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_spacing_uses_expanded_declarations(self):
        cli = os.environ['FLINT_NATIVE']
        source = b'''#define GRID(x) real :: x(2,2)
#define ARRAY field
#define START block
#define FINISH end block
#define PROC(x) real, external :: x
#define TWICE(x) ((x)+(x))
#define NOTHING
subroutine demo
GRID(field)
NOTHING
print *, fi&
&eld(1,2), ARRAY(1,2), TWICE(field(1,2))
START
PROC(field)
print *, field(3,4), ARRAY(3,4), TWICE(field(3,4))
FINISH
print *, field(1,2), max(1,2) ! preserved
#if 0
print *, max(3,4)
#endif
end
'''.replace(b'\n', b'\r\n')
        expected = source.replace(b'(3,4)', b'(3, 4)').replace(b'max(3, 4)', b'max(3,4)')
        expected = expected.replace(b'max(1,2)', b'max(1, 2)')
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'demo.F90')
            for extra in ([], ['--only', 'callable-comma-spacing']):
                path.write_bytes(source)
                cmd = [cli, 'format', '--cpp', *extra, path]
                result = subprocess.run([*cmd, '--write'], capture_output=True)
                self.assertIn(result.returncode, (0, 1), result.stderr)
                self.assertEqual(path.read_bytes(), expected)
                subprocess.run([cli, 'format', '--cpp', '--only', 'callable-comma-spacing', path],
                               check=True, capture_output=True)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_format_spacing(self):
        source = (b'\xef\xbb\xbfsubroutine demo(a, b)\r\n#if 0\r\n  hidden=a+b\r\n#endif\r\n'
                  b'  x=a+b; y=- a**2 ! keep\r\n  call f(a,b,& ! note\r\n'
                  b'    & key = max(a,b))\r\n  print *, "x=a+b"\r\nend')
        formatted = source.replace(b'x=a+b; y=- a', b'x = a + b; y = -a').replace(
            b'f(a,b,', b'f(a, b,').replace(b'key = max(a,b)', b'key=max(a, b)')
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'a file.F90')
            path.write_bytes(source)
            path.chmod(0o640)

            def run(*args, status=0):
                p = subprocess.run([os.environ['FLINT_NATIVE'], 'format', path, '--cpp', '--skip', 'indentation', *args],
                                   capture_output=True)
                self.assertEqual(p.returncode, status, p.stderr)
                return p.stdout

            report = run(status=1)
            for rule in (b'assignment-spacing', b'operator-spacing', b'callable-comma-spacing'):
                self.assertIn(rule, report)
            preview = run('--diff', status=1)
            self.assertIn(b'+  x = a + b; y = -a**2 ! keep\r\n', preview)
            self.assertEqual(path.read_bytes(), source)
            self.assertEqual(run('--diff', '--write'), preview)
            self.assertEqual(path.read_bytes(), formatted)
            self.assertEqual(path.stat().st_mode & 0o777, 0o640)
            self.assertEqual(run('--write'), b'')
            self.assertEqual(run(), b'')

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_format_selectors(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'example.F90')
            source = 'real :: h(n,n)\ndo i = 1, n\n  x  =  h(i+1,j)+max(a,b)\n  call f(a,b)\nenddo\n'
            path.write_text(source)
            cmd = [os.environ['FLINT_NATIVE'], 'format', '--write', path]
            self.assertEqual(subprocess.run([*cmd, '--only', 'typo'], capture_output=True).returncode, 2)
            self.assertEqual(path.read_text(), source)
            subprocess.check_output([*cmd, '--only', 'assignment-spacing,operator-spacing',
                                     '--only', 'callable-comma-spacing', '--skip', 'operator-spacing',
                                     '--strict', '--do-controls', '--exclude-function=F'])
            self.assertEqual(path.read_text(), 'real :: h(n,n)\ndo i=1,n\n  x = h(i+1,j)+max(a, b)\n  call f(a,b)\nenddo\n')

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_format_physical_lines(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'sample.F90')
            data = ('\ufeffprogram p\r\n \tinteger :: X   \r\n#if 0\nX\t= 1\n#endif\n'
                    'print *, "!\t" ! \tcomment\n'
                    'print *, "' + 'é'*121 + '"\n'
                    'print *, "' + 'é'*122 + '"\n'
                    '!' + 'a'*511 + '\n!' + 'a'*512 + '\nend program p  ').encode()
            path.write_bytes(data)
            names = ['trailing-whitespace', 'statement-length', 'line-length',
                     'mixed-indentation', 'statement-tabs']
            config = Path(tmp, 'flint.toml')
            config.write_text(f'[format]\nrules = {names!r}\n')
            outputs = []
            for cli in ([sys.executable, '-m', 'flint'], [os.environ['FLINT_NATIVE']]):
                cmd = [*cli, 'format', path, '--config', config, '--write']
                if len(cli) == 1:
                    cmd.append('--cpp')
                result = subprocess.run(cmd, cwd=HERE.parent, capture_output=True)
                self.assertEqual(result.returncode, 1, result.stderr)
                outputs.append(result.stdout)
                self.assertEqual(result.stdout.count(b'sample.F90:'), 6)
                for name in names:
                    self.assertIn(f': {name}:'.encode(), result.stdout)
                self.assertIn(b':4: statement-tabs:', result.stdout)
                self.assertIn(b'X\\t= 1', result.stdout)
                self.assertEqual(path.read_bytes(), data)
                result = subprocess.run([*cmd, '--only', 'line-length,statement-length',
                                         '--skip', 'line-length'], cwd=HERE.parent, capture_output=True)
                self.assertEqual(result.returncode, 1, result.stderr)
                self.assertEqual(result.stdout.count(b'sample.F90:'), 1)
                self.assertIn(b':8: statement-length:', result.stdout)
            self.assertEqual(*outputs)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_component_search(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'components.F90')
            path.write_text("""n = GV%ke + gv % KE
n = state%Gv% & ! continuation
    & ke
n = GV%keep + otherGV%ke + GV + ke
print *, 'GV%ke' ! GV%ke
#if 0
n = GV%ke
#endif
""")
            def find(query):
                output = subprocess.check_output(
                    [os.environ['FLINT_NATIVE'], 'find', query, '--cpp', '--json', path],
                    text=True)
                return [(h['line'], h['column'], h['name'])
                        for h in map(json.loads, output.splitlines())]

            self.assertEqual(find('GV%ke'), [(1, 5, 'GV%ke'), (1, 13, 'gv%KE'), (2, 11, 'Gv%ke')])
            self.assertEqual(find('state % gv % ke'), [(2, 5, 'state%Gv%ke')])
            bad = subprocess.run([os.environ['FLINT_NATIVE'], 'find', 'GV%%ke', path],
                                 capture_output=True, text=True)
            self.assertEqual(bad.returncode, 2)
            self.assertIn('component chain', bad.stderr)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_recursive_cli(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            folder = root / 'a directory'
            folder.mkdir()
            path = folder / 'file "one".F90'
            path.write_bytes(b'! item\r\ninteger :: Item\r\n! between\r\nitem = 1\r\n')
            (root / 'cycle').symlink_to(root)
            (root / 'ignore.txt').write_text('item = 3')
            (root / '.hidden.f90').write_text('item = 4')
            (root / 'z.f08').write_text('module sample\nend module\n')

            def run(*args, code=0):
                proc = subprocess.run([os.environ['FLINT_NATIVE'], *args], cwd=root,
                                      capture_output=True, text=True)
                self.assertEqual(proc.returncode, code, proc.stderr)
                return proc.stdout

            self.assertRegex(run('index'), r'Files +2\n')
            self.assertIn('module sample', run('outline', '.'))
            self.assertIn('comment', run('lexemes', path))
            self.assertEqual(run('find', 'item', '-C', '1', folder).splitlines(), [
                f'{path}-1- ! item', f'{path}:2:12: integer :: Item',
                f'{path}-3- ! between', f'{path}:4:1: item = 1'])
            hits = list(map(json.loads, run('find', 'ITEM', '--json', root).splitlines()))
            self.assertEqual(hits, [
                dict(path=str(path), line=2, column=12, name='Item'),
                dict(path=str(path), line=4, column=1, name='item')])
            self.assertEqual(run('find', 'item', 'ignore.txt'), 'ignore.txt:1:1: item = 3\n')
            self.assertEqual(run('find', 'absent', code=1), '')
            self.assertEqual(run('find', 'item', 'missing', code=2), '')
            self.assertEqual(run('find', code=2), '')

    def test_lossless_liminals(self):
        data = (b'\xef\xbb\xbf! caf\xc3\xa9\r\n#if 0\r\ninteger :: hidden ! disabled\r\n'
                b'#endif\r  real :: x; x = & ! continue\n  & 2  ! tail')
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'demo.F90')
            path.write_bytes(data)
            p = Project(path)
            s, = p.sources
            self.assertEqual(''.join(map(str, s.lexemes)).encode(), data)
            self.assertEqual(s.lexemes[0].kind, 'bom')
            self.assertEqual([str(x) for x in s.lexemes if x.kind == 'newline'],
                             ['\r\n', '\r\n', '\r\n', '\r', '\n'])
            hidden, = [x for x in s.lexemes if str(x) == 'hidden']
            self.assertTrue(hidden.inactive and hidden.liminal)
            self.assertEqual(list(p.names('hidden')), [])
            x, use = p.names('x')
            self.assertEqual(x.line, 5)
            self.assertEqual(x.tail, use.head)
            self.assertEqual([x.kind for x in x.tail], ['semicolon', 'whitespace'])
            self.assertEqual(s.statement(0)[-1].tail, [';', ' '])
            self.assertEqual(s.statement(1)[0].head, [';', ' '])
            self.assertEqual([str(x) for x in s.token(-1).head],
                             [' ', '&', ' ', '! continue', '\n', '  ', '&', ' '])
            self.assertEqual([str(x) for x in s.token(-1).tail], ['  ', '! tail'])
            parts = [str(x) for x in s.gap(0)]
            for i in range(len(s.lo)):
                token = s.token(i)
                parts.append(token.spelling)
                parts.extend(map(str, token.tail))
            self.assertEqual(''.join(parts).encode(), data)
            if os.getenv('FLINT_NATIVE'):
                output = subprocess.check_output(
                    [os.environ['FLINT_NATIVE'], '--cpp', '--lexemes', path], text=True)
                self.assertEqual(output.splitlines()[:-1], [
                    f'{path}:{x.span[0]}:{x.span[1]}: {x.kind}' + (' inactive' if x.inactive else '')
                    for x in s.lexemes])

    def test_no_active_tokens(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'demo.F90')
            for data in (b'', b'! lone comment', b'#if 0\n\xce\xb1\n#endif\n', b' \t\r\n'):
                with self.subTest(data=data):
                    path.write_bytes(data)
                    s, = Project(path).sources
                    self.assertEqual(len(s.lo), 0)
                    self.assertEqual(''.join(map(str, s.gap(0))).encode(), data)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_native_conditionals(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / 'settings.h').write_text('#include "defaults.h"\n#undef OFF\n')
            (root / 'defaults.h').write_text('#define LIMIT 4\n')
            source = root / 'demo.F90'
            source.write_text("""#include <settings.h>
#if defined(OFF) || !defined(ON)
integer :: item
#elif LIMIT * 2 + 1 == VALUE && defined/**/(ON)
  #if 0
  #include "missing.h"
  #define BAD
  #endif
  #ifndef BAD
  real :: item
  #endif
#else
logical :: item
#endif
""")
            def find(*options):
                return subprocess.check_output([os.environ['FLINT_NATIVE'], '--find', 'item',
                                                *options, source], text=True, stderr=subprocess.PIPE)
            self.assertIn('3 matches', find())
            self.assertIn(':3:12: item', find('-I', root, '-DON', '-UON'))
            selected = find('-I'+tmp, '-DOFF', '-DON', '-DVALUE=9')
            self.assertIn('1 matches', selected)
            self.assertIn(':10:11: item', selected)
            self.assertIn(':13:12: item', find('-I', root, '-DON'))
            source.write_text('#if 1\ninteger :: item\n')
            with self.assertRaises(subprocess.CalledProcessError) as error:
                find('--cpp')
            self.assertIn('missing #endif', error.exception.stderr)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_conditional_macro_expansion(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / 'flags.h').write_text(
                '#define MASK (1U << BIT)\n#define TEST(x, y) (((x) & (y)) != 0)\n'
                '#define CHECK TEST\n#define ENABLED CHECK\n#define VALUE() 0x10UL\n'
                '#define APPLY(f) f()\n'
                '#define SUM(a,b) ((a)+(b))\n#define RAW 1+2\n')
            source = root / 'conditions.F90'
            source.write_text('''#include "flags.h"
#define BIT 4
#if !defined(TEST) || TEST || defined(test)
integer :: wrong1
#elif ENABLED(SUM(APPLY(VALUE), SUM(2, 3)), MASK) && RAW*3 == 7
integer :: first
#endif
#undef BIT
#define BIT 5
#if TEST(VALUE(), MASK)
integer :: wrong2
#elif (BIT > 4 ? 010 : 1/0) == 8 && (-4 >> 1) == -2 && 0b11 == 3
integer :: second
#endif
#define A B
#define B A
#if A || (0 && 1/0)
integer :: wrong3
#elifndef ABSENT
integer :: third
#elif 1/0
integer :: wrong4
#endif
#undef TEST
#ifdef TEST
integer :: wrong5
#elifdef FLAG
integer :: fourth
#endif
''')
            result = subprocess.check_output([os.environ['FLINT_NATIVE'], 'tag', '--json', '-DFLAG', source])
            self.assertEqual([json.loads(row)['entities'][0]['name'] for row in result.splitlines()],
                             ['first', 'second', 'third', 'fourth'])

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_spliced_directive_ranges(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'splice.F90')
            for eol in (b'\n', b'\r\n', b'\r'):
                data = eol.join([b'#define MATCH(x) \\', b'  ((x) == 12)', b'#if MAT\\',
                                 b'CH(1\\', b'2) && defined/**/(MATCH)', b'integer :: selected',
                                 b'#else', b'integer :: inactive', b'#endif'])
                path.write_bytes(data)
                rows = subprocess.check_output([cli, 'tag', '--json', '--cpp', path]).splitlines()
                row, = map(json.loads, rows)
                self.assertEqual(row['line'], 6)
                self.assertEqual(data[slice(*row['span'])], b'integer :: selected')
                for options in ([], ['--cpp']):
                    lines = subprocess.check_output([cli, 'lexemes', *options, path], text=True)
                    cursor = 0
                    for line in lines.splitlines():
                        _, start, end, kind = line.rsplit(':', 3)
                        self.assertEqual(int(start), cursor)
                        cursor = int(end)
                        if cursor <= data.index(b'integer'):
                            self.assertIn(kind.strip(), ('directive', 'newline'))
                    self.assertEqual(cursor, len(data))

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_invalid_conditions_fail_at_directive(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'invalid.F90')
            for expr in ('PAIR(1)', 'PAIR(1,2', '0xg', '1/0', '1 ? 2', 'defined()', '2 + \\\n  )'):
                path.write_text(f'#define PAIR(a,b) a+b\n#if {expr}\nx=1\n#endif\n')
                result = subprocess.run([os.environ['FLINT_NATIVE'], 'index', '--cpp', path],
                                        text=True, capture_output=True)
                self.assertEqual(result.returncode, 2, expr)
                self.assertIn(f'{path}:2:', result.stderr)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_per_file_definitions(self):
        with tempfile.TemporaryDirectory() as tmp:
            first = Path(tmp, 'first.F90')
            second = Path(tmp, 'second.F90')
            first.write_text('#undef FEATURE\n#ifdef FEATURE\ninteger :: x\n#endif\n')
            second.write_text('#if defined FEATURE && (FEATURE == 2 || 1/0)\nreal :: x\n#endif\n')
            for threads in ('1', '2'):
                result = subprocess.check_output(
                    [os.environ['FLINT_NATIVE'], '-DFEATURE=2', first, second], text=True,
                    env=dict(os.environ, OMP_NUM_THREADS=threads))
                self.assertIn('Active source: 2 files, 3 token fragments, 1 statements', result)

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the library')
    def test_parallel_native_documentation(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / 'math.F90').write_text("""!> A naïve example.
module math
#define FACTOR 2
contains
!> Double the input.
subroutine twice(x)
real, intent(inout) :: x !< Value
x = FACTOR*x
end subroutine twice
end module math
""", encoding='utf8')
            (root / 'user.F90').write_text("""module user
use math
contains
subroutine run()
real :: x
call twice(x)
end subroutine run
end module user
""")
            options = dict(link_format='html', index_file='index.rst', call_graphs='dot')
            expected = generate_docs([root], root/'python', **options)
            actual = generate_docs([root], root/'native', native=True, jobs=2, **options)
            self.assertEqual(expected, actual)

            def generated(folder):
                return {p.relative_to(folder): p.read_bytes() for p in folder.rglob('*') if p.is_file()}

            self.assertEqual(generated(root/'python'), generated(root/'native'))

    @unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check to build the CLI')
    def test_native_cli(self):
        files = sorted((HERE.parent / 'tests/fixtures').glob('*.[fF]90'))

        def run(*args, threads='2'):
            return subprocess.check_output(
                [os.environ['FLINT_NATIVE'], *args, *files], text=True,
                env=dict(os.environ, OMP_NUM_THREADS=threads))

        summary = run()
        self.assertEqual(summary, run(threads='1'))
        self.assertIn('3 unit headers', summary)
        self.assertIn('module geometry', run('--outline'))
        found = run('--find', 'area')
        self.assertIn('demo.f90:4:24: AREA', found)
        self.assertIn('5 matches', found)

    def test_native_scanner_table(self):
        with tempfile.TemporaryDirectory() as tmp:
            write_states(Path(tmp))
            self.assertEqual((HERE.parent / 'src/lexical/states.inc').read_text(),
                             (Path(tmp) / 'states.inc').read_text())

    def test_host_and_import_bindings(self):
        with tempfile.TemporaryDirectory() as tmp:
            Path(tmp, 'host.F90').write_text("""module host
integer :: x
integer :: taken
type :: record
integer :: x
end type
contains
subroutine outer()
call f(x=X, other=obj%x)
contains
subroutine nested(x)
integer :: x
x = x+1
end subroutine
end subroutine
end module
""")
            Path(tmp, 'client.F90').write_text("""module client
use host, only: local => x
contains
subroutine run()
local = local+1
end subroutine
end module
""")
            p = Project(tmp)
            host = next(m for m in p.modules if m.name == 'host')
            x, component, dummy = p.names('x', within=host, role='declaration')
            self.assertEqual([(r.line, r.spelling) for r in p.references(x)],
                             [(9, 'X'), (2, 'x'), (5, 'local'), (5, 'local')])
            self.assertEqual([r.line for r in p.references(dummy)], [11, 13, 13])
            diff = ''.join(p.rename_diff(x, 'total'))
            self.assertIn('+use host, only: local => total', diff)
            self.assertIn('+call f(x=total, other=obj%x)', diff)
            self.assertNotIn('-local =', diff)
            with self.assertRaises(ValueError):
                list(p.rename_diff(x, 'taken'))
            with self.assertRaises(ValueError):
                list(p.references(component))

    def test_exact_occurrences(self):
        text = """module example
integer :: x
contains
subroutine run(n)
integer :: n; real, dimension(n) :: x, &
    y(n)
#if 0
call change(x)
#endif
print *, 'change &
 &x'
if (n>0) call change(X) ! change(x)
end subroutine run
end module example
"""
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / 'demo.F90'
            path.write_text(text)
            p = Project(path)
            module, run = p.units
            self.assertEqual([module.name, run.name], ['example', 'run'])
            self.assertEqual([h.line for h in p.names('x', within=run)], [5, 12])
            self.assertEqual([h.line for h in p.names('n', role='declaration')], [5])
            y, = p.names('Y', role='declaration')
            self.assertEqual(y.entity.location.line, 6)
            self.assertEqual(y.scope, ('example', 'run'))
            call, = p.names('change')
            self.assertEqual(call.role, 'call')
            self.assertIn('+if (n>0) call renamed(X) ! change(x)', ''.join(p.diff([call], 'renamed')))
            self.assertEqual(path.read_text(), text)


if __name__ == '__main__':
    unittest.main()

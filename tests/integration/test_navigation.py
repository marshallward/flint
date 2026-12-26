import json
import os
import subprocess
import tempfile
from pathlib import Path
import unittest


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
class NavigationTests(unittest.TestCase):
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

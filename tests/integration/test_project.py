import json
import os
import subprocess
import tempfile
from pathlib import Path
import unittest


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
class ProjectTests(unittest.TestCase):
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

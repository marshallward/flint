import json
import os
from pathlib import Path
import subprocess
import tempfile
import unittest


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
class CouplingTests(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)

    def coupling(self, *args, success=True):
        result = subprocess.run([os.environ['FLINT_NATIVE'], 'coupling', *args, 'src'],
                                cwd=self.root, capture_output=True, text=True)
        self.assertEqual(result.returncode, 0 if success else 2, result.stderr)
        if not success:
            self.assertEqual(result.stdout, '')
            return result.stderr
        return result.stdout

    def write(self, name, text):
        src = self.root / 'src'
        src.mkdir(exist_ok=True)
        (src / name).write_text(text)

    def test_diamond_inside_one_file(self):
        self.write('lib.f90', '''module Base
integer :: x, y
end module
module left
use base, only: x
use BASE, only: y
end module
module right
contains
subroutine work()
use base
end subroutine
end module
module top
use left
use right
end module
module isolated
end module
''')
        self.write('app.f90', 'program app\nuse top\nend program\n')
        data = json.loads(self.coupling('--json'))
        app = 'file:src/app.f90'
        self.assertEqual([r['name'] for r in data], ['base', 'left', 'right', 'top', app, 'isolated'])
        rows = {r['name']: r for r in data}
        self.assertEqual(rows['base']['consumers'], ['left', 'right'])
        self.assertEqual(rows['base']['total_in'], 4)
        self.assertEqual(rows['top']['dependencies'], ['left', 'right'])
        self.assertEqual(rows['top']['total_out'], 3)
        self.assertEqual(rows[app]['total_out'], 4)
        self.assertEqual(rows['isolated']['dependencies'], [])
        for row in data:
            self.assertEqual(row['fan_in'], len(row['consumers']))
            self.assertEqual(row['fan_out'], len(row['dependencies']))
        self.assertEqual(self.coupling().splitlines()[1].split(), ['2', '0', '4', '0', 'base'])

    def test_submodules_and_configuration(self):
        self.write('a.f90', 'module a\nend module\nsubmodule(a) b\nend submodule\n')
        self.write('header.inc', 'use a\n')
        self.write('c.F90', '''submodule(a:b) c
use, intrinsic :: iso_fortran_env
#ifdef PARALLEL
use mpi
#endif
include 'header.inc'
end submodule
''')
        data = json.loads(self.coupling('--json'))
        self.assertEqual([r['name'] for r in data], ['a', 'a:b', 'a:c'])
        self.assertEqual(data[-1]['dependencies'], ['a', 'a:b'])
        self.assertEqual(data[-1]['total_out'], 2)
        self.assertIn('unresolved module mpi', self.coupling('--strict', '-DPARALLEL', success=False))
        self.assertEqual(data, json.loads(self.coupling('--strict', '--external', 'mpi', '-DPARALLEL', '--json')))

    def test_missing_providers_are_advisory_only_for_coupling(self):
        self.write('a.f90', 'module a\nuse Library\nend module\n')
        self.write('b.f90', 'module b\nuse a\nuse library\nuse typo\nend module\n')
        def run(command, *args):
            return subprocess.run([os.environ['FLINT_NATIVE'], command, '--json', *args, 'src'],
                                  cwd=self.root, capture_output=True, text=True)
        report = run('coupling')
        self.assertEqual(report.returncode, 0)
        self.assertEqual(report.stderr.count('unresolved module library; assuming external'), 1)
        self.assertIn('src/b.f90: warning: unresolved module typo', report.stderr)
        a, b = json.loads(report.stdout)
        self.assertEqual(a['consumers'], ['b'])
        self.assertEqual(b['dependencies'], ['a'])
        known = run('coupling', '--external', 'LIBRARY', '--external', 'typo')
        self.assertEqual((known.stdout, known.stderr), (report.stdout, ''))
        for error in (run('coupling', '--strict'), run('dependencies')):
            self.assertEqual((error.returncode, error.stdout), (2, ''))
            self.assertIn('unresolved module library', error.stderr)
        self.write('library.f90', 'module library\nend module\n')
        linked = run('coupling', '--external', 'typo')
        self.assertEqual(linked.stderr, '')
        self.assertEqual(json.loads(linked.stdout)[0]['consumers'], ['a', 'b'])

    def test_missing_submodule_parent_still_fails(self):
        self.write('child.f90', 'submodule(parent) child\nend submodule\n')
        self.assertIn('unresolved module parent', self.coupling(success=False))

    def test_cycle_in_one_file_and_invalid_modes(self):
        self.write('loop.f90', 'module a\nuse b\nend module\nmodule b\nuse a\nend module\n')
        self.assertIn('dependency cycle', self.coupling('--json', success=False))
        for flag in ('--dot', '--make', '--build-dir'):
            self.assertIn('Usage: flint coupling', self.coupling(flag, success=False))

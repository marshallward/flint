import json
import os
from pathlib import Path
import subprocess
import tempfile
import unittest


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
class MakeDependencyTests(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        self.src = self.root / 'src'
        self.src.mkdir()
        self.fragment = self.root / 'mk/dependencies.mk'
        self.out = self.root / 'custom'
        self.out.mkdir()
        (self.root / 'VERSION').write_text('1.0\n')
        (self.root / 'data').mkdir()
        (self.root / 'data/explanations.txt').touch()
        (self.root / 'Makefile').write_bytes((Path(__file__).resolve().parents[2] / 'Makefile').read_bytes())
        self.cli = Path(os.environ['FLINT_NATIVE']).resolve()

    def generate(self, check=False, success=True):
        target = 'check-dependencies' if check else 'update-dependencies'
        result = subprocess.run(['make', '-s', target, f'DEP_FLINT={self.cli}', 'OUT=custom', 'PYTHON=false', 'FC=false'],
                                cwd=self.root, capture_output=True, text=True, env=dict(os.environ, MAKEFLAGS=''))
        self.assertEqual(result.returncode == 0, success, result.stderr)
        return result.stderr

    def dependencies(self, *args, success=True):
        result = subprocess.run([self.cli, 'dependencies', *args, 'src'], cwd=self.root, capture_output=True, text=True)
        self.assertEqual(result.returncode, 0 if success else 2, result.stderr)
        if not success:
            self.assertEqual(result.stdout, '')
            return result.stderr
        return result.stdout

    def test_direct_imports_and_includes(self):
        (self.src / 'base.f90').write_text('module Provider\nend module\n')
        (self.src / 'api.f90').write_text("module api\ninclude 'defs.inc'\nend module\n")
        (self.src / 'defs.inc').write_text("use provider\ninclude 'generated.inc'\n")
        (self.out / 'generated.inc').write_text('! No expanded tokens\n')
        (self.src / 'child.f90').write_text('submodule (api) child\nend submodule\n')
        self.generate()
        expected = self.fragment.read_text()
        self.assertIn('$(OUT)/api.o: $(OUT)/generated.inc src/defs.inc $(OUT)/base.o', expected)
        self.assertIn('$(OUT)/child.o: $(OUT)/api.o\n', expected)
        self.generate(check=True)
        (self.src / 'defs.inc').write_text('use provider\n')
        self.assertIn('make update-dependencies', self.generate(check=True, success=False))
        self.assertEqual(self.fragment.read_text(), expected)
        self.generate()
        self.assertNotIn('generated.inc', self.fragment.read_text())

    def test_invalid_graph_preserves_fragment(self):
        module = self.src / 'a.f90'
        module.write_text('module a\nend module\n')
        self.generate()
        original = self.fragment.read_bytes()
        (self.src / 'b.f90').write_text('module b\nuse a\nend module\n')
        for statement, message in [('use b', 'cycle'), ('use missing', 'unresolved module'),
                                   ("include 'missing.inc'", 'missing include')]:
            with self.subTest(statement=statement):
                module.write_text(f'module a\n{statement}\nend module\n')
                self.assertIn(message, self.generate(success=False))
                self.assertEqual(self.fragment.read_bytes(), original)

    def test_outputs_and_cpp(self):
        (self.src / 'lib.f90').write_text('module Provider\nend module\nmodule other\nend module\n')
        (self.src / 'defs.h').write_text('#define PROVIDER_NAME Provider\n')
        (self.src / 'empty.h').touch()
        (self.src / 'app.F90').write_text('''#include "defs.h"
#include "empty.h"
program app
use, intrinsic :: iso_fortran_env
use PROVIDER_NAME
use, non_intrinsic :: OTHER
#ifdef MPI
use mpi
#endif
end program
''')
        app, lib = json.loads(self.dependencies('--json'))
        self.assertEqual(lib['provides'], ['other', 'provider'])
        self.assertEqual(app['imports'], ['other', 'provider'])
        self.assertEqual(app['dependencies'], ['src/lib.f90'])
        self.assertEqual(app['includes'], ['src/defs.h', 'src/empty.h'])
        self.assertIn('src/app.F90: src/lib.f90 src/defs.h src/empty.h', self.dependencies())
        self.assertIn('app.o: src/defs.h src/empty.h lib.o', self.dependencies('--make'))
        dot = self.dependencies('--dot')
        self.assertIn('"src/app.F90" -> "src/lib.f90";', dot)
        self.assertIn('"src/app.F90" -> "src/empty.h" [style=dashed]', dot)
        self.assertIn('unresolved module mpi', self.dependencies('-DMPI', success=False))
        self.dependencies('-DMPI', '--external', 'MPI')
        self.dependencies('--dot', '--json', success=False)

    def test_nested_submodules_and_collisions(self):
        (self.src / 'a.f90').write_text('module a\nend module\nsubmodule(a) b\nend submodule\n')
        (self.src / 'sub').mkdir()
        child = self.src / 'sub/a.f90'
        child.write_text('submodule (a:b) c\nend submodule\n')
        self.assertIn('src/sub/a.f90: src/a.f90', self.dependencies())
        self.assertIn('duplicate object name', self.dependencies('--make', success=False))
        child.write_text('module A\nend module\n')
        self.assertIn('duplicate module a', self.dependencies('--json', success=False))

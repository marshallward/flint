import os
from pathlib import Path
import subprocess
import sys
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

    def generate(self, *args, success=True):
        script = Path(__file__).resolve().parents[2] / 'tools/make_dependencies.py'
        result = subprocess.run([sys.executable, script, os.environ['FLINT_NATIVE'], self.out, *args],
                                cwd=self.root, capture_output=True, text=True)
        self.assertEqual(result.returncode == 0, success, result.stderr)
        return result.stderr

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
        self.generate('--check')
        (self.src / 'defs.inc').write_text('use provider\n')
        self.assertIn('make update-dependencies', self.generate('--check', success=False))
        self.assertEqual(self.fragment.read_text(), expected)
        self.generate()
        self.assertNotIn('generated.inc', self.fragment.read_text())

    def test_invalid_graph_preserves_fragment(self):
        module = self.src / 'a.f90'
        module.write_text('module a\nend module\n')
        self.generate()
        original = self.fragment.read_bytes()
        (self.src / 'b.f90').write_text('module b\nuse a\nend module\n')
        for statement, message in [('use b', 'cycle'), ('use missing', 'unresolved modules'),
                                   ("include 'missing.inc'", 'missing include')]:
            with self.subTest(statement=statement):
                module.write_text(f'module a\n{statement}\nend module\n')
                self.assertIn(message, self.generate(success=False))
                self.assertEqual(self.fragment.read_bytes(), original)

import json
import os
import subprocess
import sys
import tempfile
from pathlib import Path
import unittest

from generate_states import HERE


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
class TagTests(unittest.TestCase):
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

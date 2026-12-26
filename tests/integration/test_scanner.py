import os
import subprocess
import tempfile
from pathlib import Path
import unittest

from fast import Project
from generate_states import HERE, write_states


class ScannerTests(unittest.TestCase):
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

    def test_native_scanner_table(self):
        with tempfile.TemporaryDirectory() as tmp:
            write_states(Path(tmp))
            self.assertEqual((HERE.parent / 'src/lexical/states.inc').read_text(),
                             (Path(tmp) / 'states.inc').read_text())

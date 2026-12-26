import json
import os
import subprocess
import tempfile
from pathlib import Path
import unittest


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
class SourceTests(unittest.TestCase):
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

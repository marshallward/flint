import json
import os
from pathlib import Path
import subprocess
import tempfile
import unittest


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'requires native CLI')
class SymbolQueries(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        self.api = self.root / 'api.f90'
        self.client = self.root / 'client.f90'
        self.api.write_text('module api\n!> Time in seconds\nreal :: Time\ncontains\n'
                            'subroutine step\nTime=Time+1\nend subroutine step\nend module\n')
        self.client.write_text('module client\nuse api, only: clock=>time, advance=>step\ncontains\n'
                               'subroutine run\ncall advance\nprint *,clock\nend\n'
                               'subroutine other\nreal :: time\ntime=4\nend\nend module\n')

    def invoke(self, *args, status=0):
        result = subprocess.run([os.environ['FLINT_NATIVE'], *args], cwd=self.root, capture_output=True)
        self.assertEqual(result.returncode, status, result)
        return result

    def rows(self, command, name, *paths):
        return [json.loads(line) for line in self.invoke(command, name, '--json', *paths).stdout.splitlines()]

    def test_definition(self):
        self.invoke('definition', 'time', status=2)
        self.invoke('definition', 'absent', status=1)
        for key in ['api::time', 'client::clock', 'client::run::clock']:
            row, = self.rows('inspect', key)
            self.assertEqual((row['definition'], row['line'], row['column']), ('api::Time', 3, 9))
            self.assertEqual(row['documentation'], 'Time in seconds')
            self.assertEqual(row['declaration'], 'real :: Time')
            self.assertEqual((row['type'], row['rank']), ('real', 0))
        self.assertEqual(self.rows('definition', 'client.f90:6:10')[0]['definition'], 'api::Time')
        self.assertEqual(self.rows('definition', 'client.f90:2:24')[0]['definition'], 'api::Time')
        self.assertEqual(self.rows('definition', 'client::advance')[0]['line'], 5)
        self.assertEqual(self.rows('definition', 'client::other::time')[0]['line'], 9)

    def test_references(self):
        rows = self.rows('references', 'api::time')
        self.assertEqual([(r['line'], r['column']) for r in rows], [(6, 1), (6, 6), (2, 23), (6, 9)])
        self.assertEqual(self.rows('references', 'client::clock'), rows)
        self.assertIn(('advance', 'call'), [(r['name'], r['kind']) for r in self.rows('references', 'step')])

    def test_include(self):
        self.api.write_text("module api\ninclude 'vars.inc'\nend module\n")
        (self.root / 'vars.inc').write_text('!> Time in seconds\nreal :: Time\n')
        row, = self.rows('definition', 'api::time', 'client.f90', '--dependency', 'api.f90')
        self.assertEqual((Path(row['path']).name, row['line']), ('vars.inc', 2))

    def test_components(self):
        self.api.write_text('module api\ntype :: grid\nreal :: x(2)\nend type\ncontains\n'
                            'subroutine run(g)\ntype(grid) :: g\nreal :: x\nx=g%x(1)\nend\nend module\n')
        row, = self.rows('inspect', 'api::grid::x', 'api.f90')
        self.assertEqual((row['rank'], row['kind']), (1, 'component'))
        row, = self.rows('references', 'api::grid::x', 'api.f90')
        self.assertEqual((row['line'], row['column']), (9, 5))
        row, = self.rows('definition', 'api.f90:9:5', 'api.f90')
        self.assertEqual(row['line'], 3)

    def test_hierarchy(self):
        self.api.write_text(self.api.read_text().replace('Time=Time+1', 'call missing'))
        rows = self.rows('hierarchy', 'api::step', '--depth=2')
        self.assertEqual([(r['direction'], r['name']) for r in rows],
                         [('callers', 'api::step'), ('callers', 'client::run'),
                          ('calls', 'api::step'), ('calls', 'missing')])

    def test_doc_links(self):
        self.invoke('docs', 'generate', '-o', 'out', '--module-links', '--link-format=html',
                    '--source-url=https://example.org/src/{path}#L{line}', 'api.f90', 'client.f90')
        api = (self.root / 'out/api.rst').read_text()
        client = (self.root / 'out/client.rst').read_text()
        self.assertIn('https://example.org/src/api.f90#L5', api)
        self.assertIn('`client <client.html>`__', api)
        self.assertEqual(client.count('`api <api.html>`__'), 1)

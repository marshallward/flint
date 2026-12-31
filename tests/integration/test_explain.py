import json
import os
from pathlib import Path
import subprocess
import tempfile
import unittest


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'requires native CLI')
class ExplainTests(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        self.source = self.root / 'Model.f90'
        self.source.write_text(
            'program demo\ninteger, parameter :: n=4\nreal(8) :: a(0:n-1), b(2)\n'
            'integer :: i\ncharacter(8) :: word\nb=a(0:3:2)+2\n'
            "word='ab'//'c'\nif(i) print *,b\nb=a\nb=missing(i)\nend\n")

    def invoke(self, *args, status=0):
        result = subprocess.run([os.environ['FLINT_NATIVE'], *args], cwd=self.root,
                                capture_output=True, text=True)
        self.assertEqual(result.returncode, status, result)
        return result.stdout

    def query(self, position, *args):
        result = json.loads(self.invoke('explain', 'Model.f90:' + position, '--json', *args))
        self.assertEqual(result['root'], result['nodes'][0]['id'])
        return result

    def test_section(self):
        selection = self.query('6:3')
        section, array = selection['nodes'][:2]
        self.assertEqual((section['rank'], section['shape']), (1, [2]))
        self.assertEqual((array['lower_bounds'], array['shape']), ([0], [4]))
        self.assertEqual(array['declaration']['line'], 3)
        self.assertEqual(array['access'], 'read')
        start, end = section['span']
        self.assertEqual(self.source.read_bytes()[start:end], b'a(0:3:2)')
        whole = self.query('6:3', '--whole')
        self.assertEqual(selection['region_span'], whole['nodes'][0]['span'])
        self.assertEqual(whole['nodes'], self.query('6:11')['nodes'])
        node = whole['nodes'][0]
        self.assertEqual((node['category'], node['kind'], node['shape']), ('real', '8', [2]))
        self.assertIn('scalar expansion', node['explanation'])
        self.assertEqual(whole['assignment'], 'valid')
        self.assertIn('scalar expansion', self.invoke('explain', 'Model.f90:6:11'))
        a = json.loads(self.invoke('inspect', 'demo::a', '--json'))
        self.assertEqual((a['lower_bounds'], a['shape']), ([0], [4]))

    def test_requirements(self):
        result = self.query('8:4')
        self.assertEqual(result['region_check'], 'conflict')
        self.assertIn('logical scalar', result['region_requirement'])
        self.assertEqual(result['nodes'][0]['basis'], 'data')
        result = self.query('9:3')
        self.assertEqual((result['assignment'], result['assignment_reason']), ('invalid', 'shape'))
        result = self.query('10:3')
        self.assertEqual(result['assignment'], 'unknown')
        node = result['nodes'][0]
        self.assertEqual(node['category'], 'unknown')
        self.assertIsNone(node['rank'])
        self.assertIsNone(node['shape'])

    def test_kind_and_length(self):
        self.assertEqual(self.query('7:10')['nodes'][0]['length'], 3)
        node = self.query('6:12', '--processor=standard')['nodes'][0]
        self.assertEqual((node['kind'], node['integer_value'], node['shape']), ('default', 2, []))
        self.assertGreater(node['rule'], 0)
        self.assertNotIn('kind_value', node)
        node = self.query('6:12', '--default-integer-8')['nodes'][0]
        self.assertEqual(node['kind_value'], 8)

    def test_provider(self):
        (self.root / 'api.f90').write_text(
            'module api\nreal :: rate\ncontains\nreal function twice(x)\nreal :: x\n'
            'twice=x+x\nend\nend module\n')
        self.source.write_text('program demo\nuse api, only: f=>twice, r=>rate\nprint *,f(r)\nend\n')
        result = self.query('3:9', 'Model.f90', '--dependency', 'api.f90')
        call, _, arg = result['nodes']
        self.assertEqual((call['basis'], call['arguments']), ('procedure', 'valid'))
        self.assertEqual(call['declaration']['line'], 4)
        self.assertEqual(arg['declaration']['line'], 2)
        self.assertEqual(Path(arg['declaration']['path']).name, 'api.f90')

    def test_include_and_continuation(self):
        (self.root / 'vars.inc').write_text('real :: x(:)\n')
        self.source.write_bytes(b"subroutine foo(x)\r\ninclude 'vars.inc'\r\nprint *,x + &\r\n  & 2\r\nend\r\n")
        x = self.query('3:9')['nodes'][0]
        self.assertEqual(Path(x['declaration']['path']).name, 'vars.inc')
        self.assertEqual(x['shape'], [None])
        self.assertEqual(self.query('4:5', '--whole')['nodes'][0]['node'], 'add')

    def test_associate_and_intrinsic(self):
        self.source.write_text('program demo\ninteger :: a(3)\nassociate(v=>a)\nprint *,size(v)\nend associate\nend\n')
        node = self.query('4:14')['nodes'][0]
        self.assertEqual(node['basis'], 'associate name')
        self.assertEqual(node['declaration']['line'], 3)
        intrinsic = self.query('4:9')['nodes'][0]
        self.assertEqual((intrinsic['basis'], intrinsic['integer_value']), ('intrinsic', 3))

    def test_misses(self):
        for pos in ['1:1', '6:99', '900:1']:
            self.assertEqual(self.invoke('explain', 'Model.f90:' + pos, '--json', status=1), '')
        for pos in ['Model.f90', 'Model.f90:0:1', 'Model.f90:abc:2']:
            self.invoke('explain', pos, status=2)
        self.invoke('inspect', 'demo::a', '--whole', status=2)

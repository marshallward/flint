import json
import os
from pathlib import Path
import subprocess
import tempfile
import unittest


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
class SemanticReports(unittest.TestCase):
    stations = Path(__file__).resolve().parents[1] / 'corpus/stations'

    def report(self, command, *args):
        return subprocess.check_output([os.environ['FLINT_NATIVE'], command, *args], text=True)

    def records(self, command, *args):
        return [json.loads(line) for line in self.report(command, '--json', *args).splitlines()]

    def test_symbols_and_signatures(self):
        rows = self.records('symbols', self.stations)
        symbols = {(r['scope'], r['name']): r for r in rows}
        component = symbols['readings::station', 'temperature']
        self.assertEqual((component['kind'], component['type'], component['rank']), ('component', 'real', 1))
        self.assertEqual(symbols['network', 'published']['corank'], 1)
        dummy = symbols['network::compare_neighbor', 'difference']
        self.assertEqual((dummy['kind'], dummy['attributes']), ('dummy', ['intent(out)']))
        compare, mean = self.records('procedures', self.stations)
        self.assertEqual(compare['arguments'], ['local', 'difference'])
        self.assertEqual((mean['name'], mean['prefix'], mean['result']), ('daily_mean', 'pure real', 'average'))
        self.assertEqual((mean['line'], mean['end_line']), (11, 14))
        self.assertIn('readings::daily_mean(site) result(average)', self.report('procedures', self.stations))
        self.assertIn('component readings::station::temperature : real rank=1', self.report('symbols', self.stations))

    def test_import_sources(self):
        readings, network = self.records('imports', self.stations)
        rename = readings['items'][1]
        self.assertEqual((rename['local'], rename['remote'], rename['resolution']), ('mean', 'daily_mean', 'project'))
        self.assertIn('mean => daily_mean (project)', self.report('imports', self.stations))
        library = self.stations / 'readings.f90'
        linked, missing = self.records('imports', '--dependency', library, self.stations / 'report.f90')
        self.assertEqual(linked['items'][1]['resolution'], 'dependency')
        self.assertEqual(linked['items'][1]['dependency_path'], str(library))
        self.assertEqual(missing['module'], network['module'])
        self.assertEqual(missing['items'][0]['resolution'], 'unavailable')

    def test_call_effects(self):
        rows = self.records('effects', self.stations)
        call, = [r for r in rows if r['kind'] == 'call']
        self.assertIn('body', call['gaps'])
        events = {e['operation']: e for e in call['events']}
        self.assertEqual(events['invoke']['name'], 'compare_neighbor')
        self.assertEqual(events['undefine']['phase'], 'entry')
        self.assertEqual(events['define']['name'], 'delta')
        self.assertEqual(events['define']['evidence'], 'interface')
        self.assertTrue(events['define']['possible'])
        self.assertTrue(any(r['kind'] == 'use' and r['gaps'] == ['statement'] for r in rows))
        text = self.report('effects', self.stations)
        self.assertIn('define? delta [body]', text)
        self.assertNotIn(': use ', text)

    def test_interface_and_guard(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / 'tasks.F90'
            path.write_text('''module tasks
use iso_fortran_env, only: int32
use other
interface
  subroutine act(i)
    import :: int32
    integer(int32) :: i
  end subroutine
end interface
contains
#ifdef RUN
subroutine run(x)
integer :: x
if (x>0) x=x-1
end subroutine
#endif
end module
''')
            act, = self.records('procedures', '--cpp', path)
            self.assertTrue(act['interface'])
            intrinsic, wildcard, host = self.records('imports', '--cpp', path)
            self.assertEqual(intrinsic['items'][0]['resolution'], 'intrinsic')
            self.assertEqual((wildcard['mode'], wildcard['items']), ('wildcard', []))
            self.assertEqual((host['scope'], host['items']), ('tasks::act', [{'local': 'int32'}]))
            rows = self.records('effects', '-DRUN', path)
            branch, = [r for r in rows if r['kind'] == 'if-stmt']
            define, = [e for e in branch['events'] if e['operation'] == 'define']
            self.assertEqual(define['guard'], branch['statement'])

    def test_incomplete_entry_does_not_consume_next_statement(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / 'unfinished.f90'
            path.write_text('subroutine work\nentry\nend\n')
            self.assertEqual([r['name'] for r in self.records('procedures', path)], ['work'])

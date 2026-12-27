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

    def test_unused_public_procedures(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            provider = root / 'provider.f90'
            provider.write_text('''module provider
private
public :: callback, exported, direct, idle, invoke, bound, specific, wrapped, via_pointer
interface invoke
  module procedure specific
end interface
type wrapper
contains
  procedure, nopass :: execute => wrapped
end type
contains
subroutine callback()
end subroutine
subroutine exported()
end subroutine
subroutine direct()
end subroutine
recursive integer function idle(n) result(r)
integer :: n
r=0
if (n>0) r=idle(n-1)
end function idle
subroutine bound() bind(c)
end subroutine
subroutine specific()
end subroutine
subroutine wrapped()
end subroutine
subroutine via_pointer()
end subroutine
subroutine hidden()
procedure(), pointer :: ptr
ptr => via_pointer
end subroutine
end module
''')
            consumer = root / 'consumer.f90'
            consumer.write_text('''program app
use provider
use provider, only: renamed => exported
call direct()
call register(callback)
end program
''')
            row, = self.records('procedures', '--unused', root)
            self.assertEqual((row['scope'], row['name'], row['arguments']), ('provider', 'idle', ['n']))
            self.assertTrue(row['unused'] and row['public'])
            self.assertIn('provider::idle(n)', self.report('procedures', '--unused', root))
            self.assertEqual([row], self.records('procedures', '--unused', provider, '--dependency', consumer))

    def test_unused_procedures_respect_module_identity(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / 'modules.f90'
            path.write_text('''module a
contains
subroutine compute()
end subroutine
end module
module b
contains
subroutine compute()
end subroutine
end module
program main
use a, only: run => compute
call run()
end program
''')
            row, = self.records('procedures', '--unused', path)
            self.assertEqual((row['scope'], row['name']), ('b', 'compute'))
            self.assertEqual(self.records('procedures', '--unused', self.stations), [])

    def test_unused_arguments(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / 'tasks.f90'
            path.write_text('''module tasks
abstract interface
  subroutine callback(dummy)
    integer :: dummy
  end subroutine
end interface
type record
  integer :: tag
end type
contains
subroutine run(n, values, cb, obj, host, tag, &
                   ignored, shadow, result_value)
integer, intent(in) :: n, tag, ignored, shadow, host
integer, intent(out) :: result_value
integer :: values(n)
procedure(callback) :: cb
type(record) :: obj
optional :: ignored
call cb(values(1))
call send(ignored=obj%tag) ! ignored
print *, 'result_value'
contains
  subroutine inner(shadow)
    integer :: shadow
    print *, HOST, shadow
  end subroutine
end subroutine
end module
''')
            rows = self.records('procedures', '--unused-arguments', path)
            self.assertEqual([(r['name'], r['position'], r['intent']) for r in rows],
                             [('tag', 6, 'in'), ('ignored', 7, 'in'), ('shadow', 8, 'in'), ('result_value', 9, 'out')])
            self.assertEqual((rows[1]['scope'], rows[1]['line'], rows[1]['column']), ('tasks::run', 12, 20))
            self.assertIn('tasks::run::ignored (position 7) intent(in)',
                          self.report('procedures', '--unused-arguments', path))
            self.assertEqual(rows, self.records('procedures', '--unused-arguments', tmp))

    def test_argument_bounds_includes_and_configuration(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / 'body.inc').write_text('print *, included\n')
            (root / 'work.F90').write_text('''character(n) function text(n, items, included, log, spare, i)
integer :: n, items, included, log, spare, i
dimension items(n)
intent(in) :: spare
include 'body.inc'
print *, (1, i=1,3)
#ifdef TRACE
print *, log
#endif
text = ' '
end function
''')
            rows = self.records('procedures', '--unused-arguments', '--cpp', root)
            self.assertEqual([r['name'] for r in rows], ['items', 'log', 'spare'])
            self.assertEqual(rows[-1]['intent'], 'in')
            rows = self.records('procedures', '--unused-arguments', '-DTRACE', root)
            self.assertEqual([r['name'] for r in rows], ['items', 'spare'])
            self.assertEqual(self.records('procedures', '--unused-arguments', self.stations), [])

    def test_argument_filter_options(self):
        for args in [('imports', '--unused-arguments'), ('procedures', '--unused', '--unused-arguments'),
                     ('procedures', '--unused-arguments', '--unused')]:
            result = subprocess.run([os.environ['FLINT_NATIVE'], *args, self.stations], capture_output=True)
            self.assertEqual(result.returncode, 2)

    def test_unused_names_and_scopes(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / 'work.f90'
            path.write_text('''module work
use kinds, only: rk, lk, ck, &
    spare => original, kept => calc, limit, api
use ops, only: operator(+), assignment(=)
use wild, renamed => original
private
public :: api
real :: value = 1.0_rk
logical :: flag = .true._lk
character :: ch = ck_'a'
integer :: bounds(limit)
contains
subroutine run()
call KEPT() ! spare
print *, 'spare'
end subroutine
end module
subroutine other()
use kinds, only: spare => original
call spare()
end subroutine
''')
            row, = self.records('imports', '--unused', path)
            self.assertEqual((row['scope'], row['module'], row['name'], row['remote']),
                             ('work', 'kinds', 'spare', 'original'))
            self.assertEqual((row['line'], row['column'], row['resolution']), (3, 5, 'unavailable'))
            self.assertIn('unused import work::spare => original from kinds', self.report('imports', '--unused', path))

    def test_unused_reexports_and_submodules(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / 'api.f90').write_text('''module api
use external_lib, only: exported
end module
module parent
use external_lib, only: in_child
private
end module
''')
            (root / 'child.f90').write_text('''submodule(parent) child
contains
subroutine execute()
call in_child()
end subroutine
end submodule
''')
            self.assertEqual(self.records('imports', '--unused', root), [])

    def test_unused_configuration_and_include(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = root / 'src'
            src.mkdir()
            (root / 'work.inc').write_text('type(station) :: site\n')
            (src / 'app.F90').write_text('''program app
use readings, only: mean => daily_mean, station
include 'work.inc'
#ifdef DISPLAY
print *, mean(site)
#endif
end program
''')
            args = ['--unused', '--dependency', self.stations / 'readings.f90', '-I', root, src]
            row, = self.records('imports', '--cpp', *args)
            self.assertEqual((row['name'], row['resolution']), ('mean', 'dependency'))
            self.assertEqual(self.records('imports', '-DDISPLAY', *args), [])
            self.assertEqual(self.records('imports', '--unused', self.stations), [])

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

import tempfile
from pathlib import Path
import unittest

from fast import Project


class PythonIndexTests(unittest.TestCase):
    def test_host_and_import_bindings(self):
        with tempfile.TemporaryDirectory() as tmp:
            Path(tmp, 'host.F90').write_text("""module host
integer :: x
integer :: taken
type :: record
integer :: x
end type
contains
subroutine outer()
call f(x=X, other=obj%x)
contains
subroutine nested(x)
integer :: x
x = x+1
end subroutine
end subroutine
end module
""")
            Path(tmp, 'client.F90').write_text("""module client
use host, only: local => x
contains
subroutine run()
local = local+1
end subroutine
end module
""")
            p = Project(tmp)
            host = next(m for m in p.modules if m.name == 'host')
            x, component, dummy = p.names('x', within=host, role='declaration')
            self.assertEqual([(r.line, r.spelling) for r in p.references(x)],
                             [(9, 'X'), (2, 'x'), (5, 'local'), (5, 'local')])
            self.assertEqual([r.line for r in p.references(dummy)], [11, 13, 13])
            diff = ''.join(p.rename_diff(x, 'total'))
            self.assertIn('+use host, only: local => total', diff)
            self.assertIn('+call f(x=total, other=obj%x)', diff)
            self.assertNotIn('-local =', diff)
            with self.assertRaises(ValueError):
                list(p.rename_diff(x, 'taken'))
            with self.assertRaises(ValueError):
                list(p.references(component))

    def test_exact_occurrences(self):
        text = """module example
integer :: x
contains
subroutine run(n)
integer :: n; real, dimension(n) :: x, &
    y(n)
#if 0
call change(x)
#endif
print *, 'change &
 &x'
if (n>0) call change(X) ! change(x)
end subroutine run
end module example
"""
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / 'demo.F90'
            path.write_text(text)
            p = Project(path)
            module, run = p.units
            self.assertEqual([module.name, run.name], ['example', 'run'])
            self.assertEqual([h.line for h in p.names('x', within=run)], [5, 12])
            self.assertEqual([h.line for h in p.names('n', role='declaration')], [5])
            y, = p.names('Y', role='declaration')
            self.assertEqual(y.entity.location.line, 6)
            self.assertEqual(y.scope, ('example', 'run'))
            call, = p.names('change')
            self.assertEqual(call.role, 'call')
            self.assertIn('+if (n>0) call renamed(X) ! change(x)', ''.join(p.diff([call], 'renamed')))
            self.assertEqual(path.read_text(), text)

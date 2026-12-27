import json
import os
from pathlib import Path
import subprocess
import tempfile
import unittest


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
class ComplexityTests(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        self.cmd = [os.environ['FLINT_NATIVE'], 'complexity', '.']

    def rows(self, *args):
        return json.loads(subprocess.check_output([*self.cmd, '--json', *args], cwd=self.root))

    def test_ownership_and_ranking(self):
        (self.root / 'app.f90').write_text('''module M
interface
  subroutine prototype()
  end subroutine
end interface
contains
subroutine outer(x)
integer x
if (x > 0 .and. x < 5) then
  call inner()
else if (x < 0) then
  x = 0
else
  return
end if
contains
subroutine inner()
do while (x > 0)
  select case(x)
  case(1,2)
    if (x == 1) exit
  case(3:4)
    cycle
  case default
    x = x - 1
  end select
end do
end subroutine
end subroutine
end module
''')
        (self.root / 'main.f90').write_text('use M\ncall outer(1)\nend\n')
        inner, outer, main = self.rows()
        self.assertEqual(inner['name'], 'M::outer::inner')
        self.assertEqual((inner['cyclomatic'], inner['nesting'], inner['line']), (5, 3, 17))
        self.assertEqual((outer['cyclomatic'], outer['nesting'], outer['statements']), (3, 1, 8))
        self.assertEqual((main['name'], main['cyclomatic'], main['statements']), ('<main>', 1, 2))
        lines = subprocess.check_output(self.cmd, cwd=self.root, text=True).splitlines()
        self.assertEqual(lines[1].split()[:4], ['5', '3', '10', inner['name']])

    def test_includes_and_cpp(self):
        (self.root / 'lib.F90').write_text('module lib\ncontains\n#include "body.inc"\nend module\n')
        (self.root / 'body.inc').write_text('''! included
integer function count_items(n)
integer n,i
count_items=0
#ifdef CHECK
if (n<0) return
#endif
do i=1,n
  count_items=count_items+1
end do
end function
''')
        row, = self.rows()
        self.assertEqual((row['cyclomatic'], row['line']), (2, 2))
        self.assertEqual(Path(row['path']).name, 'body.inc')
        self.assertEqual(self.rows('-DCHECK')[0]['cyclomatic'], 3)

    def test_control_forms(self):
        (self.root / 'loops.f90').write_text('''subroutine loops(a)
integer a(3),i
do
  if (all(a==0)) exit
  where(a>0)
    a=a-1
  elsewhere(a<0)
    a=a+1
  elsewhere
    a=0
  end where
end do
do concurrent(i=1:3)
  a(i)=i
end do
forall(i=1:3) a(i)=i
end
subroutine guards(x)
class(*) x(..)
select rank(x)
rank(0)
  select type(x)
  type is (integer)
    print *, x
  class default
  end select
rank default
end select
end
''')
        loops, guards = self.rows()
        self.assertEqual((loops['cyclomatic'], loops['nesting']), (6, 2))
        self.assertEqual((guards['cyclomatic'], guards['nesting']), (3, 2))

    def test_fixed_form_and_legacy_branches(self):
        (self.root / 'old.f').write_text('''      subroutine old(i)
      if (i) 10,20,30
 10   go to (20,30),i
 20   go to 30
 30   continue
      end
''')
        self.assertEqual(self.rows()[0]['cyclomatic'], 5)

    def test_interface_only(self):
        (self.root / 'api.f90').write_text('''module api
interface
module subroutine run()
end subroutine
end interface
end module
''')
        self.assertEqual(self.rows(), [])
        (self.root / 'impl.f90').write_text('''submodule(api) impl
contains
module procedure run
if (.true.) return
end procedure
end submodule
''')
        row, = self.rows()
        self.assertEqual((row['name'], row['cyclomatic']), ('impl::run', 2))

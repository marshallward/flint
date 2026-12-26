import json
import os
import subprocess
import tempfile
from pathlib import Path
import unittest


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
class IndexTests(unittest.TestCase):
    def test_index_case(self):
        checker = Path(os.environ['FLINT_NATIVE']).with_name('index_case')
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            client = root / 'client.F90'
            provider = root / 'provider.f90'
            provider.write_text("""module arrays
  integer, parameter :: isd=1, ied=10, jsd=1, jed=10, nz=3
  real :: h(isd:ied,jsd:jed,nz), eta(isd:ied,jsd:jed,0:nz)
  type state
    real :: var(nz+1)
  end type
end module
""")
            client.write_text("""subroutine work(i,j,k)
  use arrays, only: x=>eta, h, state
  integer :: i,j,k
  type(state) :: a
  x(I,j,k) = h(i,J,K) + a%var(k+1)
end subroutine
""")
            for paths in ((client, provider), (provider, client), ('--retain', client, provider)):
                result = subprocess.run([checker, *paths], capture_output=True, text=True)
                self.assertEqual(result.returncode, 1, result.stderr)
                self.assertIn('5 mismatches in 7 checked subscripts', result.stderr)
                self.assertEqual(result.stdout.splitlines(), [
                    f'{client}:5:5: x dimension 1: saw I, expected i (ijK bounds at {provider}:3)',
                    f'{client}:5:9: x dimension 3: saw k, expected K (ijK bounds at {provider}:3)',
                    f'{client}:5:18: h dimension 2: saw J, expected j (ijk bounds at {provider}:3)',
                    f'{client}:5:20: h dimension 3: saw K, expected k (ijk bounds at {provider}:3)',
                    f'{client}:5:31: var dimension 1: saw k, expected K (K bounds at {provider}:5)',
                ])

            # The same loop index can have different spellings in one expression.
            (root / 'shapes.h').write_text("""#define SZIB_(G) G%IsdB:G%IedB
#define SZJB_(G) G%JsdB:G%JedB
#define SZK_(G) G%ke
#define SZK0_(G) 0:G%ke
#define LAYER K
""")
            text = """#include "shapes.h"
subroutine test(G,GV,nz)
  integer :: i,j,k,nz
  real, dimension(SZIB_(G),SZJB_(G),SZK0_(GV)) :: q,other
  real :: slice(SZIB_(G),SZK_(GV)), profile(nz), opaque(10,20,30)
  real :: ambiguous(G%isd:H%ied), arbitrary(max(1,nz),:)
  do k=1,nz
    q(I-1,J,K+1) = slice(I,k) + profile(k) + other(I,J,K)
    print *, opaque(I,J,K), ambiguous(I), arbitrary(K,1), profile(LAYER)
    print *, profile(k*2), profile(1:K), profile(nz-K), 'q(i,j,k)' ! q(i,j,k)
#if 0
    print *, q(i,j,k)
#endif
  end do
end subroutine
"""
            client.write_bytes(text.replace('\n', '\r\n').encode())
            clean = subprocess.run([checker, '-I', root, client], capture_output=True, text=True)
            self.assertEqual(clean.returncode, 0, clean.stderr)
            self.assertEqual(clean.stdout, '')
            self.assertIn('0 mismatches in 9 checked subscripts', clean.stderr)
            client.write_bytes(text.replace('slice(I,k)', 'slice(I, &\n      &K)').replace('\n', '\r\n').encode())
            bad = subprocess.run([checker, '--retain', f'-I{root}', client], capture_output=True, text=True)
            self.assertEqual(bad.returncode, 1, bad.stderr)
            self.assertEqual(bad.stdout, f'{client}:9:8: slice dimension 2: saw K, expected k (Ik bounds at {client}:5)\n')

    def test_index_case_workers(self):
        checker = Path(os.environ['FLINT_NATIVE']).with_name('index_case')
        with tempfile.TemporaryDirectory() as tmp:
            paths = [Path(tmp, f'unit{i}.f90') for i in range(8)]
            expected = []
            for i, path in enumerate(paths):
                name = 'field' + 'x' * i
                # Exercise report growth and a candidate only in the last dimension.
                path.write_text(f'subroutine work{i}(k,nz)\n  integer :: k,nz\n'
                                f'  real :: {name}(3,nz+1)\n'
                                + f'  print *, {name}(1,k+1)\n' * 20 + 'end subroutine\n')
                expected.extend(f'{path}:{line}:{15 + len(name)}: {name} dimension 2: '
                                f'saw k, expected K (?K bounds at {path}:3)' for line in range(4, 24))
            for workers, flags in ((1, []), (6, []), (1, ['--retain']), (8, ['--retain'])):
                result = subprocess.run([checker, *flags, *paths], capture_output=True, text=True,
                                        env=dict(os.environ, OMP_NUM_THREADS=str(workers)))
                self.assertEqual(result.returncode, 1, result.stderr)
                self.assertIn('160 mismatches in 160 checked subscripts', result.stderr)
                self.assertEqual(result.stdout.splitlines(), expected)

    def test_index_statistics(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            source = (b'! header\r\n \r\nmodule example\r\ninteger, parameter :: n=1, k=2\r\n'
                      b'type :: pair\r\nreal :: x,y ! components\r\nend type\r\n'
                      b'interface work\r\nmodule procedure step\r\nend interface\r\n'
                      b'contains\r\nsubroutine step(X)\r\nreal :: x, temp\r\nend\r\n'
                      b'#ifdef EXTRA\r\nreal function extra()\r\nend\r\n#endif\r\nend module')
            (root / 'example.F90').write_bytes(source)
            (root / 'empty.f90').touch()

            def run(*args, threads='1'):
                return subprocess.check_output([os.environ['FLINT_NATIVE'], 'index', *args, root],
                                               text=True, env=dict(os.environ, OMP_NUM_THREADS=threads))

            basic = json.loads(run('--json'))
            self.assertEqual(basic, dict(active=False, files=2, lines=19, statements=15,
                                         bytes=len(source), programs=0, modules=1, functions=1, subroutines=1,
                                         submodules=0, separate_procedures=0))
            full = json.loads(run('--extended', '--json'))
            self.assertEqual(full, dict(basic, derived_types=1, interfaces=1, code_lines=15,
                                        comment_lines=1, blank_lines=1, preprocessor_lines=2,
                                        variables=1, parameters=2, dummy_arguments=1, type_components=2))
            self.assertEqual(full, json.loads(run('--json', '--extended', threads='2')))
            self.assertEqual(json.loads(run('--cpp', '--extended', '--json')),
                             dict(full, active=True, functions=0, statements=13))
            self.assertNotIn('Programs', run())
            self.assertNotIn('Declarations', run())
            self.assertIn('Dummy arguments', run('--extended'))
            (root / 'empty.f90').write_bytes(b'\n' * 1000)
            self.assertIn('1,019', run())

    def test_entity_roles_in_index_and_documentation(self):
        cli = os.environ['FLINT_NATIVE']
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'roles.f90')
            path.write_text('''module roles
    integer, private, parameter :: n = 2
    real, external :: callback
    procedure(real), pointer :: hook => null()
    type :: box
        procedure(real), pointer, nopass :: method => null()
    end type
contains
    function work(F, x) result(y)
        real, external :: f
        real, intrinsic :: sin
        real :: X, y
        y = f(sin(x))
    end function
end module
''')
            stats = json.loads(subprocess.check_output([cli, 'index', '--extended', '--json', path]))
            self.assertEqual((stats['variables'], stats['parameters'], stats['dummy_arguments'],
                              stats['type_components']), (1, 1, 2, 1))
            cmd = [cli, 'docs', 'check', '--arguments', path]
            result = subprocess.run(cmd, capture_output=True, text=True)
            self.assertEqual(result.returncode, 1)
            self.assertEqual([line.split('missing-documentation: ')[1] for line in result.stdout.splitlines()],
                             ['variable roles::hook', 'type roles::box', 'component roles::box::method',
                              'argument roles::work::f', 'argument roles::work::X'])
            strict = subprocess.run([*cmd, '--strict'], capture_output=True, text=True)
            self.assertIn('procedure roles::callback', strict.stdout)
            self.assertIn('variable roles::n', strict.stdout)

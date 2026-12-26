import json
import os
import subprocess
import tempfile
from pathlib import Path
import unittest


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
class StandardsTests(unittest.TestCase):
    def test_language_profiles(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp, 'features.F90')
            data = b'''program sample
integer(8) :: i, a(10)
typeof(a) :: copy
classof(obj) :: c
forall (integer(4) :: i=1:10, a(i)>0) a(i)=i
outer: do concurrent(i=1:size(a,1):2, a(i)>0) &
     shared(a) reduce(+:total)
  total=total+a(i)
end do outer
print *, i, "forall ?"
if (bad) error stop f(1,2), quiet=flag
if (bad) pause
if (i) 10,20,30
go to (10,20,30), i
do 10 i=1,10
10 continue
do 20 i=1,10
20 a(i)=0
x=(ok ? 1 : 0)
forall(i)=1
typeof(i)=2
end
'''
            path.write_bytes(data)
            cmd = [os.environ['FLINT_NATIVE'], 'tag', '--json', path]

            def rows(*flags):
                return list(map(json.loads, subprocess.check_output([*cmd, *flags]).splitlines()))

            features = rows('--features', '--std=f2018')
            self.assertEqual([f['feature'] for f in features], [
                'free-form', 'typeof', 'classof', 'forall', 'typed-forall', 'do-concurrent', 'locality',
                'reduce-locality', 'error-stop', 'quiet', 'pause', 'arithmetic-if', 'computed-goto',
                'label-do', 'nonblock-do', 'conditional'])
            self.assertEqual([f['feature'] for f in rows('--std', 'f2018')], [
                'typeof', 'classof', 'reduce-locality', 'pause', 'arithmetic-if', 'nonblock-do', 'conditional'])
            self.assertEqual([f['feature'] for f in rows('--std=f2023', '--disable-feature=forall',
                                                       '--enable-feature', 'pause')],
                             ['forall', 'arithmetic-if', 'nonblock-do'])
            self.assertEqual([f['feature'] for f in rows('--std=f95', '-L', '5')], ['typed-forall'])
            self.assertEqual([rows('--features', '--std', year, '-L', '5')[0]['status']
                              for year in ('f90','f95','f2008','f2018')],
                             ['not-introduced','standard','standard','obsolescent'])
            self.assertEqual([rows('--features', '--std', year, '-L', '13')[0]['status']
                              for year in ('f77','f90','f2018')], ['standard','obsolescent','deleted'])
            self.assertEqual(data[slice(*features[7]['span'])], b'reduce')
            self.assertEqual(features[7]['line'], 7)
            self.assertEqual(features[7]['column'], 16)
            for arg in ('--std=f2015', '--enable-feature=typo', '--disable-feature=typo'):
                self.assertEqual(subprocess.run([*cmd, arg], capture_output=True).returncode, 2)
            check = [*cmd, '--std=f2018', '--strict', '--features', '-L', '6:7']
            self.assertEqual(subprocess.run(check, capture_output=True).returncode, 1)
            self.assertEqual(subprocess.run([*check, '--enable-feature=reduce-locality'],
                                            capture_output=True).returncode, 0)
            trees = rows('--access')
            self.assertEqual([r['role'] for r in trees[4]['expressions']],
                             ['kind', 'loop_start', 'loop_end', 'mask', 'lhs', 'rhs'])
            self.assertEqual([r['role'] for r in trees[9]['expressions']], ['condition','stop_code','quiet'])
            deps = rows('--dependencies')
            indices = [[a.get('index_token') for a in r['accesses'] if a['name']=='i'] for r in deps]
            self.assertEqual(len(set(indices[4])), 1)
            self.assertTrue(indices[4][0])
            self.assertTrue(indices[5][0])
            self.assertEqual(indices[5], indices[6])
            self.assertNotEqual(indices[4][0], indices[6][0])
            self.assertEqual(indices[8], [None])
            # A policy override changes permission but never the historical status.
            listing = subprocess.check_output([cmd[0], 'tag', '--list-features', '--std=f2008',
                                               '--enable-feature=reduce-locality', '--json'])
            catalog = {r['feature']: r for r in map(json.loads, listing.splitlines())}
            self.assertEqual(len(catalog), len(listing.splitlines()))
            self.assertTrue(catalog['reduce-locality']['allowed'])
            self.assertEqual(catalog['reduce-locality']['status'], 'not-introduced')
            self.assertEqual(catalog['forall']['status'], 'standard')
            self.assertEqual(catalog['entry']['status'], 'obsolescent')
            self.assertEqual(catalog['pause']['deleted'], 1995)
            self.assertEqual(catalog['arithmetic-if']['deleted'], 2018)
            path.write_text('''program p
integer :: i, a(10)
forall(i=1:10)
  a(i)=i
end forall
print *, i
do concurrent(i=1:n:) local(x)
end do
do concurrent(i=1:n) reduce(+:)
end do
do concurrent(i=1:n) default(foo)
end do
do concurrent(i=1:n) local(x,)
end do
do concurrent(i=1:n, j=2:m, test(i,j)) reduce(max:x,y)
end do
end program
''')
            trees = rows('--access')
            for line in (7, 9, 11, 13):
                self.assertEqual(trees[line-1]['expression_coverage'], 'unsupported')
            self.assertEqual(trees[14]['expression_coverage'], 'complete')
            deps = rows('--dependencies')
            self.assertTrue(all('index_token' in a for a in deps[3]['accesses'] if a['name']=='i'))
            self.assertNotIn('index_token', deps[5]['accesses'][0])
            path.write_text('      PROGRAM P\n      DO 10 I=1,N\n      DO 10 J=1,N\n   10 CONTINUE\n      END\n')
            self.assertEqual([f['feature'] for f in rows('--features','--fixed-form')],
                             ['fixed-form','nonblock-do','nonblock-do'])

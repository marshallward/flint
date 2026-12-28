import json
import os
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path
import unittest

from generate_states import HERE


@unittest.skipUnless(os.getenv('FLINT_NATIVE'), 'use make check-integration to build the CLI')
class CLITests(unittest.TestCase):
    def test_quiet_exit_status(self):
        cli = os.environ['FLINT_NATIVE']
        fixtures = HERE.parent / 'tests/fixtures'
        for args, status, error in [
            (['find', 'absent'], 1, b''),
            (['uses', 'absent'], 1, b'flint uses: no matching definition: absent\n'),
            (['format', '--only', 'invalid'], 2, b'flint format: unknown rule: invalid\n'),
        ]:
            with self.subTest(args=args):
                result = subprocess.run([cli, *args, fixtures], capture_output=True)
                self.assertEqual((result.returncode, result.stdout, result.stderr), (status, b'', error))

    def test_command_help(self):
        cli = os.environ['FLINT_NATIVE']
        overview = subprocess.check_output([cli])
        self.assertEqual(overview, subprocess.check_output([cli, '--help']))
        for heading in (b'Explore source', b'Maintain source', b'Inspect source'):
            self.assertIn(heading, overview)
        for detail in (b'--markup', b'--only', b'gendoc', b'check-docs'):
            self.assertNotIn(detail, overview)
        for command in ('index', 'outline', 'tag', 'lexemes', 'format', 'docs', 'docs generate', 'docs check',
                        'calls', 'callers', 'uses', 'extends', 'macros', 'dependencies', 'coupling',
                        'symbols', 'imports', 'effects', 'procedures', 'complexity', 'cfg'):
            cmd = [cli, *command.split()]
            page = subprocess.check_output([*cmd, '--help'], text=True)
            self.assertTrue(page.startswith(f'Usage: flint {command} '))
            self.assertEqual(page, subprocess.check_output([*cmd, '-h'], text=True))
            self.assertIn('Examples:', page)
        self.assertEqual(subprocess.check_output([cli, 'docs']), subprocess.check_output([cli, 'docs', '--help']))

    def test_find_help(self):
        cmd = [os.environ['FLINT_NATIVE'], 'find']
        help_text = subprocess.check_output([*cmd, '--help'])
        self.assertTrue(help_text.startswith(b'Usage: flint find NAME'))
        self.assertIn(b'GV%ke', help_text)
        self.assertIn(b'--context', help_text)
        self.assertNotIn(b'--list-rules', help_text)
        self.assertEqual(subprocess.check_output([*cmd, '-h']), help_text)
        self.assertEqual(subprocess.check_output([*cmd, 'GV%ke', '--help']), help_text)
        missing = subprocess.run(cmd, capture_output=True)
        self.assertEqual(missing.returncode, 2)
        self.assertEqual(missing.stderr, help_text)

    def test_rule_explanations(self):
        cli = os.environ['FLINT_NATIVE']
        cmd = [cli, 'format']
        for rule in subprocess.check_output([*cmd, '--list-rules'], text=True).splitlines():
            expected = subprocess.check_output([sys.executable, '-m', 'flint', 'format', '--explain', rule],
                                               cwd=HERE.parent)
            actual = subprocess.check_output([*cmd, '--config', 'missing.toml', '--explain', rule])
            self.assertEqual(actual, expected, rule)
        result = subprocess.run([*cmd, '--explain=unknown'], capture_output=True)
        self.assertEqual(result.returncode, 2)
        self.assertIn(b'--list-rules', result.stderr)

    def test_completion(self):
        cli = os.environ['FLINT_NATIVE']

        def candidates(*words):
            return subprocess.check_output([cli, 'completion', '--', *words], text=True).splitlines()

        self.assertEqual(candidates('fo'), ['format'])
        self.assertEqual(candidates('dep'), ['dependencies'])
        self.assertEqual(candidates('cou'), ['coupling'])
        self.assertEqual(candidates('com'), ['complexity'])
        self.assertEqual(candidates('complexity', '--j'), ['--json'])
        self.assertEqual(candidates('cf'), ['cfg'])
        self.assertCountEqual(candidates('cfg', 'work', '--do'), ['--dot', '--dominators'])
        self.assertEqual(candidates('cfg', '--un'), ['--unreachable'])
        self.assertEqual(candidates('cfg', 'work', '--un'), ['--unreachable'])
        self.assertEqual(candidates('cfg', 'work', '--lo'), ['--loops', '--loop-deps'])
        self.assertEqual(candidates('cfg', 'work', '--vec'), ['--vectorize'])
        self.assertEqual(candidates('cfg', 'work', '--vectorize', '--obs'), ['--obstacles'])
        self.assertEqual(candidates('cfg', 'work', '--vectorize', '--strict-ie'), ['--strict-ieee'])
        self.assertEqual(candidates('cfg', 'work', '--rea'), ['--reaching'])
        self.assertEqual(candidates('coupling', '--j'), ['--json'])
        self.assertCountEqual(candidates('coupling', '--strict'), ['--strict-includes', '--strict'])
        self.assertEqual(candidates('imports', '--un'), ['--unused'])
        self.assertEqual(candidates('procedures', '--un'), ['--unused', '--unused-arguments'])
        for command in ('symbols', 'imports', 'effects', 'procedures'):
            self.assertIn(command, candidates(command[:3]))
            self.assertEqual(candidates(command, '--dep'), ['--dependency'])
        self.assertEqual(candidates('dependencies', '--ma'), ['--make'])
        self.assertEqual(candidates('outline', '--as'), ['--ascii'])
        self.assertEqual(candidates('outline', '--fl'), ['--flat'])
        self.assertEqual(candidates('do'), ['docs'])
        self.assertEqual(candidates('docs', ''), ['generate', 'check'])
        self.assertEqual(candidates('docs', 'check', '--arg'), ['--arguments'])
        self.assertEqual(candidates('docs', 'check', '--mark'), [])
        self.assertEqual(candidates('docs', 'generate', '--markup', 'do'), ['doxygen'])
        self.assertEqual(candidates('~/gfdl/mom6/sr'), [':files'])
        self.assertEqual(candidates('src'), [':files'])
        self.assertNotIn('completion', candidates(''))
        self.assertEqual(candidates('format', '--on'), ['--only'])
        self.assertEqual(candidates('format', '--explain', 'op'), ['operator-spacing'])
        self.assertEqual(candidates('format', '--explain=ind'), ['--explain=indentation'])
        self.assertEqual(candidates('format', '--only', ''),
                         subprocess.check_output([cli, 'format', '--list-rules'], text=True).splitlines())
        features = subprocess.check_output([cli, 'tag', '--list-features'], text=True).splitlines()
        for option in ('--enable-feature', '--disable-feature'):
            self.assertEqual(candidates('tag', option, ''), [line.split()[0] for line in features])
        self.assertEqual(candidates('tag', '--std=f20'),
                         ['--std=f2003', '--std=f2008', '--std=f2018', '--std=f2023'])
        self.assertEqual(candidates('format', '--skip=indentation,ass'), ['--skip=indentation,assignment-spacing'])
        self.assertEqual(candidates('gendoc', '--call-graphs', 'd'), ['dot', 'd2'])
        self.assertEqual(candidates('gendoc', '--markup=do'), ['--markup=doxygen'])
        self.assertEqual(candidates('find', 'x', '--j'), ['--json'])
        self.assertEqual(candidates('index', '--j'), ['--json'])
        self.assertEqual(candidates('index', '--ext'), ['--extended'])
        self.assertIn('--dependency', candidates('tag', '--depend'))
        self.assertEqual(candidates('calls', 'run', '--dependency', ''), [':files'])
        self.assertEqual(candidates('format', '--', '--on'), [':files'])
        self.assertEqual(candidates('gendoc', '-o', ''), [':dirs'])
        self.assertEqual(subprocess.run([cli, 'completion', 'unknown'], capture_output=True).returncode, 2)
        for shell, name in [('bash', 'flint.bash'), ('fish', 'flint.fish'), ('zsh', '_flint')]:
            script = HERE.parent / 'completions' / name
            if shutil.which(shell):
                subprocess.run([shell, '-n', script], check=True)

    @unittest.skipUnless(shutil.which('bash'), 'requires native CLI and bash')
    def test_bash_completion(self):
        env = dict(os.environ, PATH=str(Path(os.environ['FLINT_NATIVE']).parent) + os.pathsep + os.environ['PATH'])
        script = '''
source "$1"
COMP_WORDS=(flint '~/gfdl/mom6/sr')
COMP_CWORD=1
_flint
printf '%s\\n' "${COMPREPLY[@]}"
COMP_WORDS=(flint format --only = ass)
COMP_CWORD=4
_flint
printf '%s\\n' "${COMPREPLY[@]}"
COMP_WORDS=(flint format --config "a f")
COMP_CWORD=3
_flint
printf '%s\\n' "${COMPREPLY[@]}"
PATH=/nonexistent
_flint
test "${#COMPREPLY[@]}" = 0
'''
        with tempfile.TemporaryDirectory() as tmp:
            env['HOME'] = tmp
            Path(tmp, 'gfdl/mom6/src').mkdir(parents=True)
            Path(tmp, 'a file.toml').touch()
            completion = HERE.parent / 'completions/flint.bash'
            output = subprocess.check_output(['bash', '-c', script, 'bash', completion],
                                             cwd=tmp, env=env, text=True, stderr=subprocess.STDOUT)
            self.assertEqual(output.splitlines(), ['~/gfdl/mom6/src', 'assignment-spacing', 'a file.toml'])

    @unittest.skipUnless(shutil.which('tcsh'), 'requires native CLI and tcsh')
    def test_tcsh_completion(self):
        shell = shutil.which('tcsh')
        script = 'source completions/flint.tcsh; complete flint'
        for path in (str(Path(os.environ['FLINT_NATIVE']).parent), '/nonexistent'):
            result = subprocess.run([shell, '-f', '-c', script], cwd=HERE.parent,
                                    env=dict(os.environ, PATH=path), capture_output=True, text=True)
            self.assertEqual(result.stderr, '')
            if path == '/nonexistent':
                self.assertEqual(result.stdout, '')
            else:
                self.assertIn('flint completion --', result.stdout)

    def test_recursive_cli(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            folder = root / 'a directory'
            folder.mkdir()
            path = folder / 'file "one".F90'
            path.write_bytes(b'! item\r\ninteger :: Item\r\n! between\r\nitem = 1\r\n')
            (root / 'cycle').symlink_to(root)
            (root / 'ignore.txt').write_text('item = 3')
            (root / '.hidden.f90').write_text('item = 4')
            (root / 'z.f08').write_text('module sample\nend module\n')

            def run(*args, code=0):
                proc = subprocess.run([os.environ['FLINT_NATIVE'], *args], cwd=root,
                                      capture_output=True, text=True)
                self.assertEqual(proc.returncode, code, proc.stderr)
                return proc.stdout

            self.assertRegex(run('index'), r'Files +2\n')
            self.assertIn('module sample', run('outline', '.'))
            self.assertIn('comment', run('lexemes', path))
            self.assertEqual(run('find', 'item', '-C', '1', folder).splitlines(), [
                f'{path}-1- ! item', f'{path}:2:12: integer :: Item',
                f'{path}-3- ! between', f'{path}:4:1: item = 1'])
            hits = list(map(json.loads, run('find', 'ITEM', '--json', root).splitlines()))
            self.assertEqual(hits, [
                dict(path=str(path), line=2, column=12, name='Item'),
                dict(path=str(path), line=4, column=1, name='item')])
            self.assertEqual(run('find', 'item', 'ignore.txt'), 'ignore.txt:1:1: item = 3\n')
            self.assertEqual(run('find', 'absent', code=1), '')
            self.assertEqual(run('find', 'item', 'missing', code=2), '')
            self.assertEqual(run('find', code=2), '')

    def test_native_cli(self):
        files = sorted((HERE.parent / 'tests/fixtures').glob('*.[fF]90'))

        def run(*args, threads='2'):
            return subprocess.check_output(
                [os.environ['FLINT_NATIVE'], *args, *files], text=True,
                env=dict(os.environ, OMP_NUM_THREADS=threads))

        summary = run()
        self.assertEqual(summary, run(threads='1'))
        self.assertIn('3 unit headers', summary)
        self.assertIn('module geometry', run('--outline'))
        found = run('--find', 'area')
        self.assertIn('demo.f90:4:24: AREA', found)
        self.assertIn('5 matches', found)

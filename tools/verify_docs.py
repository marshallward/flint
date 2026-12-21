"""Compare the standalone documentation commands with Python on MOM6."""
from pathlib import Path
import subprocess
import sys
from tempfile import TemporaryDirectory
from time import perf_counter


def verify(cli, root):
    checkout = Path(__file__).resolve().parents[1] / 'python'
    root = root.resolve()
    source = root / 'src'
    args = [source, '-I', root / 'config_src/memory/dynamic_symmetric']
    python = [sys.executable, '-m', 'flint']
    exclude = ['--exclude', source / 'parameterizations/CVmix']
    def compare_pages(tmp, markup):
        expected = Path(tmp, 'python-' + markup)
        actual = Path(tmp, 'native-' + markup)
        command = ['docs', 'generate', *args, *exclude, '-j', '6', '--markup', markup]
        py_reports = Path(tmp, 'py-reports')
        native_reports = Path(tmp, 'native-reports')
        py_args, native_args = [], []
        if markup == 'plain':
            command.extend(['--call-graphs', 'dot', '--index', 'index.rst', '--link-format', 'html'])
            py_args = ['--reports', py_reports]
            native_args = ['--reports', native_reports]
        subprocess.run([*python, *command, *py_args, '-o', expected],
                       cwd=checkout, check=True)
        start = perf_counter()
        subprocess.run([cli, *command, *native_args, '-o', actual], check=True)
        elapsed = perf_counter() - start
        pages = {p.name for p in expected.glob('*.rst')}
        if not pages or pages != {p.name for p in actual.glob('*.rst')}:
            raise AssertionError('Different or empty module page sets')
        for name in sorted(pages):
            if (expected / name).read_bytes() != (actual / name).read_bytes():
                raise AssertionError(f'Different {markup} documentation for {name}')
        print(f'{markup}: {len(pages)} byte-identical pages; native generation {elapsed * 1000:.1f} ms')
        if markup == 'plain':
            for report in py_reports.iterdir():
                if report.read_bytes() != (native_reports / report.name).read_bytes():
                    raise AssertionError(f'Different report: {report.name}')
            print('HTML destinations, index and generation reports matched')
            graphs = {p.name for p in expected.glob('*.dot')}
            if not graphs or graphs != {p.name for p in actual.glob('*.dot')}:
                raise AssertionError('Different or empty call graph sets')
            for name in sorted(graphs):
                if (expected / name).read_bytes() != (actual / name).read_bytes():
                    raise AssertionError(f'Different call graph for {name}')
            print(f'{len(graphs)} byte-identical DOT graphs included in plain generation')

    with TemporaryDirectory() as tmp:
        for markup in ('plain', 'rst', 'doxygen'):
            compare_pages(tmp, markup)

    for options in ([], ['--strict', '--arguments']):
        command = ['docs', 'check', *args, *options]
        reference = subprocess.run([*python, *command, *exclude], cwd=checkout, capture_output=True)
        result = subprocess.run([cli, *command, *exclude], capture_output=True)
        if reference.returncode not in (0, 1):
            raise RuntimeError(reference.stderr.decode())
        if (reference.returncode, reference.stdout, reference.stderr) != (
                result.returncode, result.stdout, result.stderr):
            raise AssertionError(f'Different diagnostics for docs check {options}')
        print(result.stderr.decode().strip())


if __name__ == '__main__':
    verify(sys.argv[1], Path(sys.argv[2]))

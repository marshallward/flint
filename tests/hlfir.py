"""Verify Flint's textual HLFIR, then compare with a separate GNU build."""
from pathlib import Path
import os
import subprocess
import sys
import tempfile


fixtures = Path(__file__).resolve().with_suffix('')
flang = os.environ.get('FLANG', 'flang')
fir_opt = os.environ.get('FIR_OPT', 'fir-opt')
gnu = os.environ.get('GFORTRAN', 'gfortran')


def run(*cmd):
    return subprocess.run(cmd, check=True, stdout=subprocess.PIPE).stdout


def reject_cases(exe, work):
    source = (fixtures / 'axpy.f90').read_text()
    path = work / 'bad.f90'

    def reject(text):
        path.write_text(text)
        test = subprocess.run([exe, path], capture_output=True)
        if test.returncode != 1 or test.stdout or b'hlfir: statement' not in test.stderr:
            raise RuntimeError(f'expected clean rejection of {text!r}: {test.stderr}')

    for old, new in [
        ('i=1,n', 'i=1,n,2'),
        ('i=1,n', 'i=0,n'),
        ('a,x(n)', 'a,x(:)'),
        ('y(n)', 'y(0:n)'),
        ('x(i)', 'x(i+1)'),
        ('x(i)', 'abs(x(i))'),
        ('real, intent(in)', 'real(8), intent(in)'),
        ('real, intent(in)', 'integer, intent(in)'),
        ('real, intent(inout)', 'real, pointer, intent(inout)'),
        ('intent(inout)', 'intent(in)'),
        ('a*x(i)', 'a*missing'),
        ('end do', 'call sink(y)\n    end do'),
        ('end subroutine', 'end subroutine\nsubroutine other\nend'),
        ('do i=', '#define IGNORED 1\n    do i='),
        ('do i=', '!$omp parallel do\n    do i='),
    ]:
        if old not in source:
            raise ValueError(old)
        reject(source.replace(old, new))
    whole = (fixtures / 'array_sum.f90').read_text()
    for bad in [whole.replace('x + y', 'x(1) + y'), whole.replace('x + y', 'y + n'),
                whole.replace('n,x,y', 'n,x,y,m').replace(':: n', ':: n,m').replace('x(n)', 'x(m)')]:
        reject(bad)


def check(exe, work):
    reject_cases(exe, work)
    # Change argument order, names, expression structure and declaration order.
    diff = work / 'difference.f90'
    diff.write_text('''subroutine Difference(out,x,y)
    implicit none
    integer, intent(in) :: X,Y
    integer, intent(out) :: out
    out=(x-y)*X
end
''')
    update = work / 'update.f90'
    update.write_text('''subroutine update(b,a,count)
    implicit none
    integer, intent(in) :: count
    real, intent(in) :: a(count)
    real, intent(inout) :: b(count)
    integer j
    do j=1,count
        b(j)=a(j)-b(j)
    enddo
end
''')
    sources = [fixtures / 'add.f90', fixtures / 'axpy.f90', fixtures / 'array_sum.f90', diff, update]
    modules = []
    for src in sources:
        mlir = work / (src.stem + '.mlir')
        ir = run(exe, src)
        if b'hlfir.assign' not in ir or b'hlfir.declare' not in ir:
            raise ValueError(f'missing HLFIR operations for {src}')
        if src.stem == 'array_sum' and (b'hlfir.elemental' not in ir or b'fir.do_loop' in ir):
            raise ValueError('whole-array expression should reach Flang without an explicit loop')
        mlir.write_bytes(ir)
        run(fir_opt, mlir, '-o', os.devnull)
        modules.append(mlir)

    driver = work / 'driver.o'
    run(gnu, '-fcheck=all', '-c', fixtures / 'driver.f90', '-o', driver)
    run(gnu, driver, *sources, '-o', work / 'reference')
    expected = run(work / 'reference')
    for flags in [['-O0'], ['-O3', '-vectorize-loops', '-Rpass=loop-vectorize']]:
        objects = []
        for module in modules:
            obj = module.with_suffix('.o')
            run(flang, '-fc1', '-x', 'mlir', *flags, '-emit-obj', module, '-o', obj)
            objects.append(obj)
        # The reference objects and source files never enter this link.
        # At -O0, whole-array assignment can call the Flang runtime.
        run(flang, driver, *objects, '-lgfortran', '-o', work / 'candidate')
        if run(work / 'candidate') != expected:
            raise RuntimeError(f'GNU and Flint/Flang results differ at {flags[0]}')
        print(f'{flags[0]}: scalar and array kernels matched GNU Fortran')


if __name__ == '__main__':
    with tempfile.TemporaryDirectory(prefix='flint-hlfir-') as directory:
        check(Path(sys.argv[1]).resolve(), Path(directory))

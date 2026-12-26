"""Check the F2023 inventory against Flint's native CLI without compiling fixtures."""
import argparse
from collections import Counter, defaultdict
import csv
import json
from pathlib import Path
import re
import subprocess
import tempfile


ROOT = Path(__file__).resolve().parents[1]
INVENTORY = ROOT / 'docs/intrinsics.csv'

# Typed controls for the result rules, plus representative missing cases.
# Each enclosing CALL is just a way to obtain one unambiguous argument tree.
ACTUALS = {
    'abs': '-2', 'allocated': 'a', 'any': '[.true.]', 'associated': 'p',
    'image_index': 'co, [1]', 'int': '1.5', 'lcobound': 'co', 'max': '1,2',
    'min': '1,2', 'null': 'mold=p', 'num_images': '', 'present': 'opt',
    'real': '1', 'size': '[1,2]', 'sqrt': '4.0', 'this_image': '',
    'kind': '1.0', 'rank': 'a', 'shape': '[1,2]',
    'selected_char_kind': "'ascii'", 'selected_int_kind': '9', 'selected_real_kind': '15', 'selected_logical_kind': '8',
    'lbound': '[1,2]', 'ubound': '[1,2]', 'all': '[.true.]', 'count': '[.true.]',
    'product': '[1,2],1', 'maxval': '[1,2],.true.', 'minval': '[1,2],mask=[.true.,.false.]',
    'trim': "'abc '", 'ucobound': 'co', 'merge': '1,2,.true.',
    'sum': '[1,2]', 'len': "'abc'", 'reshape': '[1,2],[2]', 'conjg': '(1.,2.)',
    'dble': '1', 'ieee_is_nan': '1.0', 'c_associated': 'c_null_ptr', 'c_sizeof': 'ci',
}

UNARY_REAL = ('acos acosd acosh acospi asin asind asinh asinpi atanh bessel_j0 bessel_j1 bessel_y0 bessel_y1 '
              'cos cosd cosh cospi erf erfc erfc_scaled exp fraction gamma log log_gamma log10 rrspacing '
              'sin sind sinh sinpi spacing tan tand tanh tanpi')
ACTUALS.update(dict.fromkeys(UNARY_REAL.split(), '0.25'))
ACTUALS.update(aimag='(1.,2.)', acosh='2.')
PAIR_REAL = 'atan2 atan2d atan2pi dim dprod hypot nearest sign'
ACTUALS.update(dict.fromkeys(PAIR_REAL.split(), '1.,2.'))
ACTUALS.update(dict.fromkeys(['atan', 'atand', 'atanpi'], '1.'))
ACTUALS.update(mod='3,2', modulo='3,2', scale='1.,2', set_exponent='1.,2')
ROUNDING = 'aint anint ceiling floor nint exponent'
ACTUALS.update(dict.fromkeys(ROUNDING.split(), '1.5'))
ACTUALS.update(cmplx='1.', logical='.true.', huge='[1]', ieee_is_finite='1.')
ACTUALS.update(achar='65', char='0', iachar="'x'", ichar="'x'", repeat="'ab',2")
ACTUALS.update(dict.fromkeys('adjustl adjustr len_trim'.split(), "' x '"))
ACTUALS.update(dict.fromkeys('lge lgt lle llt scan index verify'.split(), "'ab','b'"))

SPECIFIC_VALUES = {'default integer': '2', 'default real': '0.5', 'default complex': '(1.,2.)',
                   'default character': "'a'", 'double precision real': '0.5d0'}

# First alternative only, using ACTUALS above. A second alternative with a
# known result must not conceal a regression in the typed control.
EXPECTED_CATEGORY = {
    'integer': 'len len_trim index scan verify iachar ichar '
               'huge reshape abs count image_index int kind lbound lcobound max maxval min minval num_images product '
               'rank shape size sum this_image ubound ucobound mod modulo ceiling floor nint exponent '
               'selected_char_kind selected_int_kind selected_real_kind selected_logical_kind',
    'logical': 'all allocated any associated present logical ieee_is_finite ieee_is_nan lge lgt lle llt',
    'real': 'real dble sqrt aimag atan atand atanpi scale set_exponent aint anint ' + UNARY_REAL + ' ' + PAIR_REAL,
    'complex': 'conjg cmplx',
    'character': 'trim adjustl adjustr repeat achar char',
}

VALID_ARGUMENTS = {'size', 'rank', 'kind', 'shape', 'allocated', 'present', 'lbound', 'ubound',
                   'all', 'any', 'count', 'sum', 'product', 'maxval', 'minval'}
VALID_ARGUMENTS.update(UNARY_REAL.split(), ['abs', 'sqrt', 'aimag', 'conjg'])
VALID_ARGUMENTS.update(PAIR_REAL.split(), 'atan atand atanpi mod modulo scale set_exponent'.split())
VALID_ARGUMENTS.update(ROUNDING.split())
VALID_ARGUMENTS.update('int real dble cmplx logical'.split())
VALID_ARGUMENTS.update(['min', 'max', 'huge', 'reshape', 'ieee_is_nan', 'ieee_is_finite'])
VALID_ARGUMENTS.update('trim adjustl adjustr repeat achar char iachar ichar len len_trim index scan verify lge lgt lle llt'.split())
VALID_ARGUMENTS.update(name for name in ACTUALS if name.startswith('selected_'))


def specific_args(row):
    generic = row['result']
    binary = generic in {'atan2', 'dim', 'dprod', 'index', 'lge', 'lgt', 'lle', 'llt',
                         'max', 'min', 'mod', 'sign', 'real(max)', 'real(min)', 'int(max)', 'int(min)'}
    return ','.join([SPECIFIC_VALUES[row['arguments']]] * (2 if binary else 1))


def inventory():
    with INVENTORY.open(newline='') as source:
        rows = list(csv.DictReader(source))
    keys = {(r['provider'], r['entity'], r['name']) for r in rows}
    if len(keys) != len(rows):
        raise ValueError('duplicate inventory entry')
    for table, count in [('Table 16.2', 57), ('Table 16.3', 22), ('Table 18.1', 8), ('Table 18.2', 29)]:
        if sum(r['reference'] == table for r in rows) != count:
            raise ValueError(f'check {table}')
    for prefix, last in [('16.9', 218), ('17.11', 66), ('18.2.3', 9)]:
        refs = [r['reference'] for r in rows if r['reference'].startswith(prefix + '.')]
        if refs != [f'{prefix}.{i}' for i in range(2, last + 1)]:
            raise ValueError(f'check the procedure sequence in {prefix}')
    counts = Counter(r['provider'] for r in rows)
    if counts != {'intrinsic': 296, 'ieee_arithmetic': 78, 'ieee_exceptions': 20,
                  'ieee_features': 13, 'iso_c_binding': 49, 'iso_fortran_env': 42}:
        raise ValueError(f'check the J3/24-007 inventory: {counts}')
    native = (ROOT / 'src/intrinsics/intrinsics.inc').read_text()
    entries = re.findall(r"intrinsic_entry\('([a-z0-9_]+)',\s*([a-z_]+)", native)
    catalog = dict(entries)
    if len(catalog) != len(entries) or len(entries) != native.count('intrinsic_entry('):
        raise ValueError('duplicate or malformed native catalog entry')
    generic_names = {r['name'] for r in rows if r['reference'].startswith('16.9.')}
    tests = '\n'.join(path.read_text() for path in (ROOT / 'tests/integration').glob('test_*.py'))
    for row in rows:
        name = row['name']
        if (name in catalog) != (row['callable_list'] == 'listed'):
            raise ValueError(f'update callable_list for {name}')
        if name in catalog:
            family = catalog[name]
            if row['reference'].startswith('16.9.'):
                expected = 'generic_' + row['entity'].split()[-1]
            elif row['entity'].endswith('specific') and name not in generic_names:
                expected = 'specific_function'
            elif row['provider'] == 'iso_c_binding' and row['entity'].endswith(('function', 'subroutine')):
                expected = 'c_procedure'
            elif row['provider'] == 'iso_fortran_env' and row['entity'].endswith('function'):
                expected = 'environment_procedure'
            else:
                expected = family  # Shared spelling, e.g. the INT8 extension and module parameter.
            if family != expected:
                raise ValueError(f'{name}: expected {expected}, found {family}')
        evidence = row['evidence']
        if evidence.startswith('test_') and f'def {evidence}(' not in tests:
            raise ValueError(f'check evidence for {name}: {evidence}')
    return rows


def fixture(rows, rename):
    lines = []
    sites = {}
    groups = defaultdict(list)
    for row in rows:
        groups[row['provider']].append(row)
    for provider, entries in groups.items():
        lines.append(f'subroutine probe_{provider}(opt)')
        prefix = 'local_' if rename and provider != 'intrinsic' else ''
        if provider != 'intrinsic':
            if rename:
                for row in entries:
                    name = row['name']
                    designator = f'operator({name})' if row['entity'] == 'operator' else f'{prefix}{name} => {name}'
                    lines.append(f'use, intrinsic :: {provider}, only: {designator}')
            else:
                lines.append(f'use, intrinsic :: {provider}')
        lines.extend(['integer, optional :: opt', 'integer, allocatable :: a(:)',
                      'integer, pointer :: p', 'integer, save :: co[*]'])
        if provider == 'iso_c_binding':
            lines.append(f'integer({prefix}c_int) :: ci')
        for row in entries:
            if row['entity'] == 'type':
                name = row['name']
                lines.append(f'type({prefix}{name}) :: v_{name}')
        for row in entries:
            name = row['name']
            local = prefix + name
            entity = row['entity']
            if entity in ('constant', 'type', 'operator') or entity.endswith('specific'):
                value = local
                if entity == 'type':
                    value = 'v_' + name
                elif entity == 'operator':
                    value = f'{prefix}ieee_up {name} {prefix}ieee_down'
                elif entity.endswith('specific'):
                    value = f'{name}({specific_args(row)})'
                lines.append(f'call observe({value})')
                sites[len(lines)] = row
                continue
            for i, signature in enumerate(row['arguments'].split(' | ')):
                # For the structural sweep, use placeholder identifiers for
                # required operands. These are syntax probes, not valid calls.
                args = signature[1:-1].split('[')[0].strip()
                if i == 0 and name in ACTUALS:
                    args = ACTUALS[name]
                    if rename and name == 'c_associated':
                        args = 'local_c_null_ptr'
                call = f'{local}({args})'
                if row['entity'].endswith('subroutine'):
                    lines.append(f'call {call}')
                else:
                    lines.append(f'call observe({call})')
                sites[len(lines)] = row
        lines.append('end subroutine')
    return '\n'.join(lines) + '\n', sites


def observe(cli, source, sites):
    command = [cli, 'tag', '--access', '--json', source]
    rows = map(json.loads, subprocess.check_output(command).splitlines())
    found = {}
    for statement in rows:
        line = statement['line']
        if line not in sites:
            continue
        entry = sites[line]
        subroutine = entry['entity'].endswith('subroutine')
        role = 'callee' if subroutine else 'argument'
        expressions = statement['expressions']
        if statement['expression_coverage'] != 'complete' or any(e['parse'] != 'complete' for e in expressions):
            raise ValueError(f"{entry['name']} at line {line}: incomplete expression")
        tree, = (e['tree'] for e in expressions if e['role'] == role)
        root = tree['nodes'][tree['root'] - 1]
        if entry['entity'].endswith(('function', 'specific')) and root['kind'] != 'reference':
            raise ValueError(f"{entry['name']}: expected reference")
        if subroutine and root.get('access') != 'call':
            raise ValueError(f"{entry['name']}: expected call site")
        found[line] = root
    if found.keys() != sites.keys():
        raise ValueError(f'missing probe lines: {sites.keys() - found.keys()}')
    return found


def argument_controls(cli, details):
    calls = {'size(1)': 'invalid', 'size([1],dim=2)': 'invalid', 'size([1],dim=i)': 'unknown',
             'size(kind=4)': 'invalid', 'present(1)': 'invalid', 'allocated(1)': 'invalid',
             'associated(1)': 'invalid', 'any([.true.],dim=2)': 'invalid', 'kind(i)': 'valid',
             'sum([1,2],[.true.])': 'invalid', 'sum([1,2],missing)': 'unknown',
             'count([.true.],kind=i)': 'invalid', 'ubound(1)': 'invalid',
             'rank(missing)': 'unknown', 'shape(i,kind=i)': 'invalid'}
    with tempfile.TemporaryDirectory() as work:
        path = Path(work, 'arguments.f90')
        path.write_text('program probe\ninteger i\n' + ''.join(f'call observe({c})\n' for c in calls) + 'end\n')
        sites = {line: {'entity': 'function', 'name': call} for line, call in enumerate(calls, 3)}
        for line, root in observe(cli, path, sites).items():
            call = sites[line]['name']
            status = root.get('argument_status', 'unchecked')
            if calls[call] and status != calls[call]:
                raise ValueError(f'{call}: unexpected argument status: {root}')
            if details:
                print('argument control:', call, status, root.get('argument_reason', '-'), root['type'])


def review(cli, details=False):
    rows = inventory()
    categories = {name: kind for kind, group in EXPECTED_CATEGORY.items() for name in group.split()}
    for label, select in [('generic', lambda r: r['reference'].startswith('16.9.')),
                          ('specific', lambda r: r['entity'].endswith('specific')),
                          ('module', lambda r: r['provider'] != 'intrinsic')]:
        group = [r for r in rows if select(r)]
        print(label, len(group), 'rows;', sum(r['callable_list'] == 'listed' for r in group),
              'spellings on callable list')
    with tempfile.TemporaryDirectory() as work:
        path = Path(work, 'review.f90')
        for rename in (False, True):
            text, sites = fixture(rows, rename)
            lines = text.splitlines()
            path.write_text(text)
            for source in (path, path.parent):
                roots = observe(cli, source, sites)
                bound, typed, parameters, checked = set(), set(), set(), set()
                for line, row in sites.items():
                    root = roots[line]
                    name = row['name']
                    key = (row['provider'], name)
                    fact = root['type']
                    if row['entity'].endswith('function') and root.get('binding') == 'intrinsic':
                        bound.add(key)
                    if row['entity'].endswith('function') and fact['category'] != 'unknown':
                        typed.add(key)
                    if row['entity'].endswith('function') and name in categories and key not in checked:
                        if name in VALID_ARGUMENTS and root.get('argument_status') != 'valid':
                            raise ValueError(f'{key}: unexpected argument status: {root}')
                        if name == 'associated' and root.get('argument_status') != 'unknown':
                            raise ValueError(f'{key}: unexpected argument status: {root}')
                        expected = {'category': categories[name], 'kind': 'double' if name in ('dprod', 'dble') else 'default',
                                    'rank': int(name in ('lbound', 'ubound', 'lcobound', 'ucobound', 'shape', 'reshape'))}
                        if root.get('binding') != 'intrinsic' or fact != expected:
                            raise ValueError(f'{key}: unexpected control result: {root}')
                        checked.add(key)
                    if row['binding'] == 'parameter':
                        expected = {'category': 'integer', 'kind': 'default',
                                    'rank': int(row['result'].endswith(' vector'))}
                        if row['result'] == 'character':
                            expected = {'category': 'character', 'rank': 0}
                        if root.get('module_parameter') != '::'.join(key) or fact != expected:
                            raise ValueError(f'{key}: unexpected parameter identity or type: {root}')
                        parameters.add(key)
                    if row['entity'] == 'type' and fact['category'] != 'derived':
                        raise ValueError(f'{key}: missing syntactic derived type')
                    if details:
                        print(line, row['reference'], lines[line-1], root.get('binding', '-'), fact)
                if {name for _, name in checked} != set(categories):
                    raise ValueError('missing typed control')
                for field, observed in [('binding', bound), ('inference', typed)]:
                    expected = {(r['provider'], r['name']) for r in rows
                                if r['entity'].endswith('function') and r[field] == 'partial'}
                    if expected != observed:
                        raise ValueError(f'review {field}: added {observed-expected}, lost {expected-observed}')
                print('ONLY rename' if rename else 'wildcard', 'file' if source == path else 'project',
                      f'{len(roots)} probe sites, {len(bound)} intrinsic functions bound,',
                      f'{len(typed)} with category, {len(parameters)} parameters verified')
    argument_controls(cli, details)


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--cli', default='build/flint')
    parser.add_argument('--details', action='store_true')
    args = parser.parse_args()
    review(args.cli, args.details)

"""flint format command

:copyright: Copyright 2021 Marshall Ward, see AUTHORS for details.
:license: Apache License, Version 2.0, see LICENSE for details.
"""
import os
import sys
from importlib.resources import files

import flint
from flint.formatting import physical
from flint.formatting.rules import ALL_RULES
from flint.formatting.config import configured_rules, load_config
from flint.formatting.runner import check_spacing, report_spacing


def _names(values):
    if values is None:
        return None
    return [name.strip() for value in values for name in value.split(',') if name.strip()]


def format_statements(srcdirs=(), includes=None, excludes=None, *, only=None,
                      skip=(), list_rules=False, write=False, diff=False,
                      strict=None, do_controls=None, excluded_functions=None, indent=None,
                      config=None, standard=True, explain=None):
    """Report formatting issues; preview or write available spacing fixes."""
    if explain is not None:
        # The shared manual also documents native-only rules. Keep rule
        # selection and --list-rules limited to this executable's checks.
        pages = files('flint.formatting').joinpath('explanations.txt').read_text(encoding='utf-8')
        entries = dict(page.split('\n', 1) for page in pages.removeprefix('# ').split('\n# '))
        if explain not in entries:
            raise ValueError(f'Unknown rule: {explain}. Use --list-rules to see available rules.')
        print(explain)
        print(entries[explain].rstrip())
        return 0
    if list_rules:
        print('\n'.join(ALL_RULES))
        return 0
    settings = load_config(config)
    checks, diagnostics = configured_rules(
        settings, only=_names(only), skip=_names(skip), strict=strict,
        do_controls=do_controls, excluded_functions=excluded_functions, indent=indent,
    )
    if excludes is None:
        excludes = settings.get('exclude')
    if not srcdirs:
        raise ValueError('Provide at least one source path, or use --list-rules')
    if not checks and not diagnostics:
        return 0
    project = flint.parse(*srcdirs, includes=includes, excludes=excludes, standard=standard)
    found = False
    # Diagnose before writing: source locations belong to the parsed snapshot.
    line_rules = diagnostics.keys() & physical.RULES.keys()
    for name, issue in _issues(project, diagnostics, line_rules):
        found = True
        print(f'{issue.path}:{issue.line_number}: {name}: {issue.message}')
        print(f'  {issue.original}')
    if write or diff:
        proposals = check_spacing(project, checks.values(), check_line_length='line-length' in line_rules)
        status = report_spacing(proposals, write=write, diff=diff)
        return int(found or status)
    # Named reports use the same project. Per-rule results identify precisely
    # which policy proposed a change; fixing combines all rules before writing.
    for name, check in checks.items():
        for result in check_spacing(project, (check,)):
            found = True
            seen = set()
            for change in result.changes:
                if change.line_number not in seen:
                    seen.add(change.line_number)
                    print(f'{change.path}:{change.line_number}: {name}: {change.original}')
    return int(found)


def _issues(project, diagnostics, line_rules):
    for name, check in diagnostics.items():
        if name not in line_rules:
            for source in project.sources:
                for issue in check(source):
                    yield name, issue
    if line_rules:
        color = sys.stdout.isatty() and 'NO_COLOR' not in os.environ
        for source in project.sources:
            yield from physical.issues(source, line_rules, color=color)

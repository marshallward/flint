"""Command line interface to flint.

:copyright: Copyright 2021 Marshall Ward, see AUTHORS for details.
:license: Apache License, Version 2.0, see LICENSE for details.
"""
import argparse
import sys

import flint
import flint.tools.format
import flint.tools.gendoc
import flint.tools.tag
import flint.tools.checkdocs


def parse():
    """Parse the command line inputs and execute the subcommand."""

    # Construct the argument parser
    parser = argparse.ArgumentParser()
    parser.add_argument(
        '--version',
        action='version',
        version='flint {0}'.format(flint.__version__)
    )

    subparsers = parser.add_subparsers(title='commands', metavar='COMMAND')

    # Subcommand setup
    # TODO: argparse has some method for registering args over multiple cmds

    # Arguments
    arg_srcdirs = {
        'flags': ('srcdirs',),
        'parameters': {
            'action': 'store',
            'metavar': 'dir',
            'type': str,
            'nargs': '+',
            'help': 'Source code directory'
        }
    }

    arg_incdirs = {
        'flags': ('--include', '-I'),
        'parameters': {
            'action': 'append',
            'dest': 'includes',
            'metavar': 'incdir',
            'type': str,
            'help': 'Preprocessor #include directories'
        }
    }

    arg_exclude = {
        'flags': ('--exclude',),
        'parameters': {
            'action': 'append',
            'dest': 'excludes',
            'metavar': 'excl',
            'type': str,
            'help': 'Exclude directory from project'
        }
    }

    # gendoc flags
    # NOTE: Should we make this mandatory (i.e. positional)?
    arg_docdir = {
        'flags': ('--output', '-o'),
        'parameters': {
            'action': 'store',
            'dest': 'docdir',
            'default': 'docs',
            'help': 'Documentation output directory',
        }
    }

    # reformat
    format_cmd = subparsers.add_parser('format', help='Check formatting and apply fixes')
    format_cmd.set_defaults(run_cmd=flint.tools.format.format_statements)
    format_cmd.add_argument('srcdirs', nargs='*', metavar='path', help='Source files or directories')
    format_cmd.add_argument(*arg_incdirs['flags'], **arg_incdirs['parameters'])
    format_cmd.add_argument(*arg_exclude['flags'], **arg_exclude['parameters'])
    format_cmd.add_argument('--only', action='append', help='Comma-separated rule names; repeatable')
    format_cmd.add_argument('--skip', action='append', default=[], help='Rule names to skip; repeatable')
    format_cmd.add_argument('--list-rules', action='store_true', help='List available formatting rules')
    format_cmd.add_argument('--explain', metavar='RULE', help='Explain a formatting rule and show examples')
    format_cmd.add_argument('--config', metavar='PATH', help='Use this TOML file instead of discovering flint.toml')
    format_cmd.add_argument('--write', action='store_true', help='Apply spacing fixes in place')
    format_cmd.add_argument('--diff', action='store_true', help='Print proposed unified diffs')
    format_cmd.add_argument('--strict', action=argparse.BooleanOptionalAction, default=None,
                            help='Require exact spacing and two extra indent levels for declaration continuations')
    format_cmd.add_argument('--do-controls', action=argparse.BooleanOptionalAction, default=None,
                            help='Also normalize DO-control spacing')
    format_cmd.add_argument('--exclude-function', dest='excluded_functions', action='append', default=None,
                            metavar='NAME', help='Skip comma spacing for this callable; repeatable')

    docs_cmd = subparsers.add_parser('docs', help='Generate and check documentation')
    docs = docs_cmd.add_subparsers(title='commands', metavar='COMMAND', required=True)
    gendoc_cmd = docs.add_parser('generate', help='Write reStructuredText reference pages')
    gendoc_cmd.set_defaults(run_cmd=flint.tools.gendoc.generate_docs)
    gendoc_cmd.add_argument(*arg_srcdirs['flags'], **arg_srcdirs['parameters'])
    gendoc_cmd.add_argument(*arg_docdir['flags'], **arg_docdir['parameters'])
    gendoc_cmd.add_argument(*arg_incdirs['flags'], **arg_incdirs['parameters'])
    gendoc_cmd.add_argument(*arg_exclude['flags'], **arg_exclude['parameters'])
    gendoc_cmd.add_argument('--native', action='store_true',
                            help='Scan source files with the Fortran library (make -C fortran)')
    gendoc_cmd.add_argument('-j', '--jobs', type=int, default=1,
                            help='Number of parallel documentation extraction workers')
    gendoc_cmd.add_argument('--link-format', choices=('html',), default=None,
                            help='Target format for cross-module links (default: local links only)')
    gendoc_cmd.add_argument('--call-graphs', choices=('dot', 'svg'), default=None,
                            help='Export call graphs; SVG requires Graphviz dot')
    gendoc_cmd.add_argument('--graph-depth', type=int, default=1,
                            help='Caller/callee neighborhood depth (default: 1)')
    gendoc_cmd.add_argument('--markup', choices=('plain', 'rst', 'doxygen'), default='plain',
                            help='Source documentation format (default: plain prose)')
    gendoc_cmd.add_argument('--include-private', action='store_true',
                            help='Generate diagrams for private procedures as well')
    gendoc_cmd.add_argument('--graph-fontsize', type=float,
                            help='Graphviz font size in points')
    gendoc_cmd.add_argument('--reports', help='Directory for generation diagnostics')
    gendoc_cmd.add_argument('--index', dest='index_file', metavar='FILE.rst',
                            help='Generate a module index alongside the module pages')
    gendoc_cmd.add_argument('--index-title', default='API reference',
                            help='Title for the optional module index')

    # Documentation presence (no rendering).
    checkdocs_cmd = docs.add_parser('check', help='Report missing documentation')
    checkdocs_cmd.set_defaults(run_cmd=flint.tools.checkdocs.check_docs)
    checkdocs_cmd.add_argument('srcdirs', nargs='+', metavar='path')
    checkdocs_cmd.add_argument(*arg_incdirs['flags'], **arg_incdirs['parameters'])
    checkdocs_cmd.add_argument(*arg_exclude['flags'], **arg_exclude['parameters'])
    checkdocs_cmd.add_argument('--arguments', action='store_true',
                               help='Also require documentation for dummy arguments')
    checkdocs_cmd.add_argument('--strict', action='store_true',
                               help='Restore all deferred documentation checks, including private parameters and selected headers')
    checkdocs_cmd.add_argument('--defer-include', dest='defer_includes', action='append', default=[],
                               metavar='PATH',
                               help='Defer descriptions originating in this header; --strict restores checks')

    # tag
    tag_cmd = subparsers.add_parser('tag', help='Annotate statements with their classification')
    tag_cmd.set_defaults(run_cmd=flint.tools.tag.tag_statements)
    tag_cmd.add_argument(*arg_srcdirs['flags'], **arg_srcdirs['parameters'])
    tag_cmd.add_argument(*arg_incdirs['flags'], **arg_incdirs['parameters'])
    tag_cmd.add_argument(*arg_exclude['flags'], **arg_exclude['parameters'])

    for command in (format_cmd, gendoc_cmd, checkdocs_cmd, tag_cmd):
        command.add_argument(
            '--standard', action=argparse.BooleanOptionalAction, default=True,
            help='Reject Q-exponent literals (not yet full standards validation)',
        )

    # If no argument given, then print the help page
    if len(sys.argv) == 1:
        parser.print_help()
        sys.exit()

    # Keep the original spellings out of help while supporting existing scripts.
    argv = sys.argv[1:]
    if argv == ['docs']:
        docs_cmd.print_help()
        return 0
    if argv[0] in ('gendoc', 'check-docs'):
        argv = ['docs', 'generate' if argv[0] == 'gendoc' else 'check', *argv[1:]]
    args = parser.parse_args(argv)
    run_cmd = args.run_cmd

    run_args = vars(args)
    run_args.pop('run_cmd')
    commands = {flint.tools.format.format_statements: format_cmd,
                flint.tools.gendoc.generate_docs: gendoc_cmd,
                flint.tools.checkdocs.check_docs: checkdocs_cmd,
                flint.tools.tag.tag_statements: tag_cmd}
    if run_cmd in commands:
        try:
            result = run_cmd(**run_args)
            return None if run_cmd is flint.tools.gendoc.generate_docs else result
        except ValueError as error:
            commands[run_cmd].error(str(error))
    return run_cmd(**run_args)

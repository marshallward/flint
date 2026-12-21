"""The flint Lexer.

``Lexer`` is an iterator which is initalized by an input stream (usually a
file) and each iteration returns the next complete Fortran statement.

:copyright: Copyright 2021 Marshall Ward, see AUTHORS for details.
:license: Apache License, Version 2.0, see LICENSE for details.
"""
from collections import deque
from collections import OrderedDict
import os
import re
import sys

from flint.scanner import Scanner
from flint.macros import expand_at
from flint.statement import Statement
from flint.token import ExpansionGap, PToken, TokenKind, classify_lexeme, _token_from_lexeme


def _unterminated_cpp_comment(scanner, token):
    raise ValueError('CPP block comment crosses a directive line or is unterminated')


cpp_scanner = re.Scanner([
    (r'/\*[^\r\n]*?\*/', None),
    (r'//[^\r\n]*', None),
    (r'/\*[^\r\n]*', _unterminated_cpp_comment),
    (r'defined', lambda scanner, token: token),
    (r'[_A-Za-z][_0-9a-zA-Z]*', lambda scanner, token: token),
    (r'[0-9]+', lambda scanner, token: token),
    (r'\(', lambda scanner, token: token),
    (r'\)', lambda scanner, token: token),
    (r'\*', lambda scanner, token: token),
    (r'/', lambda scanner, token: token),
    (r'\+', lambda scanner, token: token),
    (r'-', lambda scanner, token: token),
    (r'!', lambda scanner, token: token),
    (r'>>', lambda scanner, token: token),
    (r'>=', lambda scanner, token: token),
    (r'>', lambda scanner, token: token),
    (r'<<', lambda scanner, token: token),
    (r'<=', lambda scanner, token: token),
    (r'<', lambda scanner, token: token),
    (r'==', lambda scanner, token: token),
    (r'&&', lambda scanner, token: token),
    (r'&', lambda scanner, token: token),
    (r'\|\|', lambda scanner, token: token),
    (r'\|', lambda scanner, token: token),
    (r'\s+', None),
])


cpp_operate = {
    '(': lambda x: x,
    '!': lambda x: not x,
    'defined': lambda x, y: x in y,
    '*': lambda x, y: x * y,
    '/': lambda x, y: x // y,
    '+': lambda x, y: x + y,
    '-': lambda x, y: x - y,
    '>>': lambda x, y: x >> y,
    '<<': lambda x, y: x << y,
    '==': lambda x, y: x == y,
    '>': lambda x, y: x > y,
    '>=': lambda x, y: x >= y,
    '<': lambda x, y: x < y,
    '<=': lambda x, y: x <= y,
    '&': lambda x, y: x & y,
    '^': lambda x, y: x ^ y,
    '|': lambda x, y: x | y,
    '&&': lambda x, y: x and y,
    '||': lambda x, y: x or y,
}


cpp_op_rank = {
    '(': 13,
    '!': 12,
    'defined': 12,
    '*': 11,
    '/': 11,
    '+': 10,
    '-': 10,
    '>>': 9,
    '<<': 9,
    '>': 8,
    '>=': 8,
    '<': 8,
    '<=': 8,
    '==': 7,
    '&': 6,
    '^': 5,
    '|': 4,
    '&&': 2,
    '||': 2,
    ')': 1,
    '$': 1,
    None: 0,
}


class Lexer(object):
    """An iterator which returns the lexemes from an input stream."""
    def __init__(self, source, include_paths=None, *, macros=None, fn_macros=None,
                 standard=True, scanner=None):
        self.standard = standard
        self.source = source
        self.include_paths = include_paths if include_paths else []

        # A reuseable Lexeme scanner
        self.scanner = scanner if scanner is not None else Scanner(standard=standard)

        # Cached statements from preprocessed headers
        self.includes = deque()

        # Split line cache
        self.cache = []

        # Preprocessor macros
        # NOTE: Macros are applied in order of #define, so use OrderedDict
        self.macros = OrderedDict() if macros is None else macros
        self.fn_macros = OrderedDict() if fn_macros is None else fn_macros

        # Preprocessor conditional state.  stop_parsing means the current
        # conditional branch is inactive and its statements are liminal text.
        self.stop_parsing = False
        self.pp_group_stack = []

        # TODO: Define as an input?  It will depend on the state of source.
        self.line_number = 0

        # Gather (and preprocess) leading liminal tokens before iteration
        self.prior_tail = self.get_liminals()

        # TODO: f90lex integration
        self.current_line = None

    def __iter__(self):
        return self

    def next(self):
        return self.__next__()

    def __next__(self):
        # Return `#include` statments if cached, and exit immediately
        if self.includes:
            inc_stmt = self.includes.popleft()
            # Strip the statement of liminals and display strings
            statement = Statement([
                PToken(tok[:], pp='', is_macro_anchor=getattr(tok, 'is_macro_anchor', False))
                for tok in inc_stmt
            ])
            statement.line_number = self.line_number
            statement.source_visible = False
            # Keep physical evidence separate from the hidden expansion used for
            # source round-tripping. Nested includes retain the ultimate origin.
            statement.origin_statement = getattr(inc_stmt, 'origin_statement', inc_stmt)
            statement.source_path = getattr(inc_stmt, 'source_path', None)

            self.current_line = statement
            return statement

        # If no self.includes, tokenize as usual
        prior_tail = self.prior_tail

        statement_tokens = []
        line_number = self.line_number

        line_continue = True
        while line_continue:
            line_continue = False

            # Gather lexemes for the next statement
            if self.cache:
                lexemes = self.cache
                self.cache = []
            else:
                # NOTE: This can only happen on the final iteration.
                #   This is because we call get_liminals() at __init__(), and
                #   then conditionally call it again if cache is empty.
                #
                # The one exception is the final line, for which the internal
                # for-loop returns nothing.
                #
                # In all conceivable cases, next(source) raises StopIteration.
                # But for now, I will leave this in case of the unforeseen.

                # Preprocessing
                # XXX: Preprocessing has an "head-tail" problem, where we need
                #   to resolve both before and after each iteration.
                #   Here we are preprocessing the final liminal tail
                preproc = (lx for lx in self.prior_tail if lx[0] == '#')
                for pp in preproc:
                    self.preprocess(pp)

                line = next(self.source)
                self.line_number += 1
                lexemes = self.scanner.parse(line)

            # Reconstruct any line continuations
            if lexemes[0] == '&':
                # First check if the split is separated by whitespace
                lx_split = prior_tail[0].isspace() or lexemes[1].isspace()

                # If no separating whitespace, try to split via Scanner
                if not lx_split:
                    new_lx = resplit_tokens(statement_tokens[-1], lexemes[1],
                                           standard=self.standard)
                    lx_split = len(new_lx) > 1

                # The token has been split, try to reconstruct it here.
                if not lx_split:
                    # XXX: Not sure why the [:2] slice is here...?
                    tok = PToken(''.join(new_lx[:2]))

                    if isinstance(statement_tokens[-1], PToken):
                        pp_toks = statement_tokens[-1].pp
                    else:
                        pp_toks = [str(statement_tokens[-1])]

                    tok.pp = pp_toks + prior_tail + ['&', lexemes[1]]
                    prior_tail = []

                    tok.head = statement_tokens[-1].head
                    tok.tail = prior_tail

                    # Assign the new reconstructed token
                    statement_tokens[-1] = tok
                    lexemes = lexemes[2:]
                else:
                    # Store '&' as liminal and proceed as normal
                    prior_tail.append('&')
                    lexemes = lexemes[1:]

            # Build tokens from lexemes
            for lx in lexemes:
                if lx.isspace() or lx[0] == '!':
                    prior_tail.append(lx)

                elif lx == ';':
                    # Pull liminals and semicolons from the line
                    idx = lexemes.index(';')
                    for lxm in lexemes[idx:]:
                        # NOTE: Line continuations after ; are liminals
                        if is_liminal(lxm) or lxm == '&':
                            prior_tail.append(lxm)
                            idx += 1
                        else:
                            break

                    self.cache = lexemes[idx:]
                    self.prior_tail = prior_tail
                    break

                elif lx == '&':
                    idx = lexemes.index('&')
                    prior_tail += lexemes[idx:] + self.get_liminals(stop_at_semicolon=True)
                    line_continue = True
                    break

                else:
                    tok = _token_from_lexeme(lx, prior_tail)
                    statement_tokens.append(tok)
                    prior_tail = tok.tail

        # Expand complete invocations, including arguments split across lines,
        # before lookahead can process subsequent #define/#undef directives.
        statement_tokens = self.expand_macros(statement_tokens)
        if not self.cache:
            statement_tokens[-1].tail.extend(self.get_liminals())
            self.prior_tail = statement_tokens[-1].tail

        statement = Statement(statement_tokens)
        statement.line_number = line_number
        statement.source_path = getattr(self.source, 'name', None)
        self.current_line = statement
        return statement

    def expand_macros(self, tokens):
        # Most statements contain no macros. Avoid allocating a second token
        # list and invoking the recursive expander for each ordinary token.
        for index, token in enumerate(tokens):
            if token.original in self.macros or token.original in self.fn_macros:
                break
        else:
            return tokens
        values = [token.original for token in tokens]
        result = tokens[:index]
        while index < len(tokens):
            replacement = expand_at(values, index, self.macros, self.fn_macros)
            if replacement is None:
                result.append(tokens[index])
                index += 1
                continue
            end, expanded = replacement
            # Include internal gaps (comments and continuations), but leave the
            # outer gaps attached to tokens so source coordinates still work.
            original = ''.join(str(token) + ''.join(token.tail)
                               for token in tokens[index:end - 1]) + str(tokens[end - 1])
            if values[index] in self.macros or not expanded:
                output = [PToken(values[index], pp=original, is_macro_anchor=True)]
                output.extend(PToken(value) for value in expanded)
            else:
                output = [PToken(value) for value in expanded]
                output[0].pp = original
            output[0].head = tokens[index].head
            output[-1].tail = tokens[end - 1].tail
            # Only the outer gaps exist in source. The invocation (including
            # its arguments) is already rendered in full by the first token.
            for left, right in zip(output, output[1:]):
                left.tail = right.head = ExpansionGap()
            result.extend(output)
            index = end
        return result

    def conditional_macros(self):
        # A function macro counts as defined, but its bare name in an integer
        # expression is not an invocation and evaluates to zero.
        return {**self.macros, **{name: [name, '0'] for name in self.fn_macros}}

    def get_liminals(self, *, stop_at_semicolon=False):
        lims = []
        for line in self.source:
            self.line_number += 1
            lexemes = self.scanner.parse(line)

            split = 0
            while (split < len(lexemes) and is_liminal(lexemes[split])
                   and not (stop_at_semicolon and lexemes[split] == ';')):
                split += 1
            new_lims = lexemes[:split]
            lims += new_lims

            # Apply preprocessing to set up subsequent statements
            for item in new_lims:
                if item.startswith('#'):
                    lims.extend(self.preprocess(item) or [])

            # Statements are liminals if preprocessing has suspended parsing
            stmt = lexemes[split:]
            if self.stop_parsing:
                lims += stmt
            else:
                self.cache = stmt
                if self.cache:
                    break

        return lims

    def preprocess(self, line):
        assert line[0] == '#'
        line = line[1:]

        # Comments and whitespace produce no preprocessing tokens. The
        # original directive remains in the source liminals.
        tokens, remainder = cpp_scanner.scan(line)
        if not tokens and not remainder:
            return

        words = line.strip().split(None, 1)
        directive = words[0]

        conditional_directives = {
            'if', 'ifdef', 'ifndef', 'elif', 'else', 'endif',
        }
        if self.stop_parsing and directive not in conditional_directives:
            return

        # Macros

        if directive == 'define':
            # macro_name = words[1]
            # replacement = words[2] if len(words) == 3 else ''

            # My berk scanner needs an endline
            scanner = Scanner(standard=self.standard)
            lexemes = scanner.parse(words[1] + '\n')
            function_like = len(lexemes) > 1 and lexemes[1] == '('

            # NOTES:
            # - We currently do not track whitespace created by macros.
            # - This also strips the endline.
            pp_lexemes = [lx for lx in lexemes if not lx.isspace()]

            # Preprocessor line continuation handler
            continuation_lines = []
            while pp_lexemes and pp_lexemes[-1] == '\\':
                next_line = next(self.source)
                continuation_lines.append(next_line)
                self.line_number += 1
                lexemes = scanner.parse(next_line.lstrip())

                pp_lexemes = pp_lexemes[:-1] + [
                    lx for lx in lexemes if not lx.isspace()
                ]

            macro_name = pp_lexemes[0]

            # NOTE: Use `lexemes` to ensure no whitespace between name and `(`.
            if function_like:
                # Function-like macro
                rpar_idx = pp_lexemes.index(')')
                macro_vars = [lx for lx in pp_lexemes[2:rpar_idx] if lx != ',']
                macro_toks = pp_lexemes[rpar_idx+1:]

                self.fn_macros[macro_name] = (macro_vars, macro_toks)
                self.macros.pop(macro_name, None)
            else:
                # Object-like macro
                self.macros[macro_name] = pp_lexemes
                self.fn_macros.pop(macro_name, None)
            return continuation_lines

        elif directive == 'undef':
            identifier = words[1].strip()
            self.macros.pop(identifier, None)
            self.fn_macros.pop(identifier, None)

        # Conditionals

        elif directive == 'if':
            expression = words[1] if len(words) > 1 else '0'
            self.start_conditional(cpp_expr_eval(expression, self.conditional_macros()))

        elif directive == 'ifdef':
            macro = tokens[1] if len(tokens) == 2 and not remainder else ''
            self.start_conditional(macro in self.macros or macro in self.fn_macros)

        elif directive == 'ifndef':
            macro = tokens[1] if len(tokens) == 2 and not remainder else ''
            self.start_conditional(macro not in self.macros and macro not in self.fn_macros)

        elif directive == 'elif':
            expression = words[1] if len(words) > 1 else '0'
            self.continue_conditional(cpp_expr_eval(expression, self.conditional_macros()))

        elif directive == 'else':
            self.continue_conditional(True)

        elif directive == 'endif':
            self.end_conditional()

        # Headers (this can't possibly be working...)

        elif directive.startswith('include'):
            if self.stop_parsing:
                return
            # This directive uniquely does not require a whitespace delimiter.
            if directive != 'include':
                inc_fpath = directive.replace('include', '', 1)
                words[0] = 'include'
                words.insert(1, inc_fpath)

            assert (words[1][0], words[1][-1]) in (('"', '"'), ('<', '>'))
            inc_fname = words[1][1:-1]

            # Search for path of include file
            inc_path = None
            for ipath in self.include_paths:
                test_path = os.path.join(ipath, inc_fname)
                if os.path.isfile(test_path):
                    inc_path = test_path
                    break

            if inc_path:
                with open(inc_path, encoding='utf-8', newline='') as inc:
                    # Share the macro environment before leading directives are
                    # processed by the constructor, not after their definitions
                    # and conditional results have already been consumed.
                    lexer = Lexer(inc, self.include_paths, macros=self.macros,
                                  fn_macros=self.fn_macros, standard=self.standard)
                    self.includes = deque()
                    for stmt in lexer:
                        self.includes.append(stmt)
            else:
                filename = getattr(self.source, 'name', '<unknown>')
                print('flint: {}: Include file {} not found; skipping.'
                      ''.format(filename, inc_fname), file=sys.stderr)

        # What else is there?  #pragma, #line, #error, ... ?

        else:
            filename = getattr(self.source, 'name', '<unknown>')
            print('flint: {}: unsupported preprocess directive: {}'
                  ''.format(filename, line).rstrip(), file=sys.stderr)

    def start_conditional(self, active):
        parent_inactive = self.stop_parsing
        branch_taken = active and not parent_inactive
        self.pp_group_stack.append({
            'parent_inactive': parent_inactive,
            'branch_taken': branch_taken,
        })
        self.stop_parsing = parent_inactive or not active

    def continue_conditional(self, active):
        if not self.pp_group_stack:
            return

        group = self.pp_group_stack[-1]
        if group['parent_inactive'] or group['branch_taken']:
            self.stop_parsing = True
        else:
            self.stop_parsing = not active
            group['branch_taken'] = active

    def end_conditional(self):
        if not self.pp_group_stack:
            self.stop_parsing = False
            return

        group = self.pp_group_stack.pop()
        self.stop_parsing = group['parent_inactive']


def is_liminal(lexeme):
    return lexeme.isspace() or lexeme[0] in '!#' or lexeme in (';', '\ufeff')


def cpp_macro_value(macros, token):
    if token not in macros:
        return '0'

    values = macros[token]
    if len(values) <= 1:
        return '1'

    value = ''.join(str(item) for item in values[1:])
    return value if value.isdigit() else '1'


def cpp_operand_value(macros, value):
    if isinstance(value, str):
        if value.isidentifier():
            value = cpp_macro_value(macros, value)
        if value.isdigit():
            value = int(value)
    return value


def cpp_expr_eval(expr, macros=None):
    if macros is None:
        macros = {}

    results, remainder = cpp_scanner.scan(expr.strip())
    if remainder:
        return False

    results.append('$')

    stack = []
    prior_op = None
    tokens = iter(results)

    for tok in tokens:
        if tok in cpp_op_rank.keys():
            while cpp_op_rank[tok] <= cpp_op_rank[prior_op]:
                if tok in ('!', 'defined', '('):
                    break

                second = stack.pop()
                op = stack.pop()

                if op == '(':
                    value = second
                elif op == '!':
                    second = cpp_operand_value(macros, second)
                    value = cpp_operate[op](second)
                elif op == 'defined':
                    value = cpp_operate[op](second, macros)
                else:
                    first = stack.pop()
                    first = cpp_operand_value(macros, first)
                    second = cpp_operand_value(macros, second)
                    value = cpp_operate[op](first, second)

                prior_op = stack[-1] if stack else None
                stack.append(value)

            if tok != ')':
                stack.append(tok)
                prior_op = tok
        elif tok.isdigit() or tok.isidentifier():
            stack.append(tok)
        else:
            return False

    eol = stack.pop()
    assert eol == '$'
    return bool(cpp_operand_value(macros, stack.pop()))


def resplit_tokens(first, second, *, standard=True):
    first = first[:] if isinstance(first, PToken) else str(first)
    # NOTE: Scanner needs an endline, and split strings expect line
    #   continuations in order to track the delimiter across multiple lines, so
    #   we append these when needed.
    delimiter = None
    if classify_lexeme(first) is TokenKind.STRING:
        delimiter = next(char for char in first if char in "'\"")
    str_split = delimiter is not None and not second.endswith(delimiter)
    if str_split:
        lx_join = first + second + '&' + '\n'
    else:
        lx_join = first + second + '\n'

    scanner = Scanner(standard=standard)
    new_lx = scanner.parse(lx_join)

    # NOTE: Remove the redudant Scanner markup tokens
    if str_split:
        new_lx = new_lx[:-2]
    else:
        new_lx = new_lx[:-1]

    return new_lx

"""Diagnostic-only checks on physical lines, including inactive branches."""
from functools import partial
from io import StringIO
from pathlib import Path

from flint.formatting.indentation import Issue

CODE_LIMIT = 132
LINE_LIMIT = 512


def _code(text, tokens):
    if tokens and tokens[-1].startswith('!'):
        text = text[:-len(tokens[-1])]
    return text.rstrip(' \t\v\f')


def validate_spacing(source, original, formatted, *, check_line_length):
    """Reject a line's combined edits if its code or full line grows past a limit.

    Spacing changes affect only gaps between tokens. Use the original
    comment boundary so a literal '!' cannot hide a long statement.
    """
    before = StringIO(original, newline='')
    after = list(StringIO(formatted, newline=''))
    blocked = []
    candidates = {}
    for number, (old, new) in enumerate(zip(before, after, strict=True), 1):
        if len(new) > len(old) and len(new) > CODE_LIMIT:
            candidates[number] = (old, len(new) - len(old))
    if candidates:
        for number, tokens in enumerate(source.lines, 1):
            if number not in candidates:
                continue
            old, delta = candidates.pop(number)
            text = old.rstrip('\r\n')
            if number == 1:
                text = text.removeprefix('\ufeff')
            if len(_code(text, tokens)) + delta > CODE_LIMIT:
                reason = 'statement-length: skipping spacing edits: code would exceed 132 characters'
            elif check_line_length and len(text) + delta > LINE_LIMIT:
                reason = 'line-length: skipping spacing edits: line would exceed 512 characters'
            else:
                continue
            blocked.append((number, reason))
            after[number-1] = old
        if candidates:
            raise ValueError(f'{source.path}: cannot validate proposed spacing against physical lines')
    return (''.join(after) if blocked else formatted), tuple(blocked)


def issues(source, selected, *, color=False):
    """Yield (rule, issue) pairs for all selected checks in one pass."""
    path = Path(source.path)
    tab = '\033[31m\\t\033[0m' if color else '\\t'
    left, right = ('\033[31m', '\033[0m') if color else ('|', '|')
    for number, tokens in enumerate(source.lines, 1):
        if number == 1 and tokens and tokens[0] == '\ufeff':
            tokens = tokens[1:]
        if not tokens:
            continue
        # Token is a str subclass; joining directly would lowercase names.
        text = ''.join(map(str, tokens))
        trimmed = text.rstrip(' \t\v\f')
        if 'trailing-whitespace' in selected and len(trimmed) < len(text):
            sample = (trimmed + '\033[41m' + text[len(trimmed):] + '\033[0m'
                      if color else text + '↵')
            yield 'trailing-whitespace', Issue(path, number, sample, 'Trailing whitespace')
        if 'statement-length' in selected and len(trimmed) > CODE_LIMIT:
            if len(_code(text, tokens)) > CODE_LIMIT:
                sample = text[:CODE_LIMIT] + left + text[CODE_LIMIT:] + right
                yield 'statement-length', Issue(path, number, sample, 'Code exceeds 132 characters')
        if 'line-length' in selected and len(text) > LINE_LIMIT:
            sample = text[:LINE_LIMIT] + left + text[LINE_LIMIT:] + right
            yield 'line-length', Issue(path, number, sample, 'Line exceeds 512 characters')
        if '\t' not in text:
            continue
        indent = tokens[0] if tokens[0].isspace() else ''
        body = text[len(indent):]
        if 'mixed-indentation' in selected and '\t' in indent and ' ' in indent:
            sample = indent.replace('\t', tab) + body
            yield 'mixed-indentation', Issue(path, number, sample, 'Mixed tabs and spaces in indentation')
        if 'statement-tabs' in selected and any(t.isspace() and '\t' in t for t in tokens[1:]):
            sample = indent + body.replace('\t', tab)
            yield 'statement-tabs', Issue(path, number, sample, 'Tab between tokens')


def _check(source, *, name):
    for _, issue in issues(source, (name,)):
        yield issue


RULES = {name: partial(_check, name=name) for name in (
    'trailing-whitespace', 'statement-length', 'line-length', 'mixed-indentation', 'statement-tabs',
)}

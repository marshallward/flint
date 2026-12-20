"""Diagnostic-only checks on physical lines, including inactive branches."""
from functools import partial
from pathlib import Path

from flint.formatting.indentation import Issue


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
        if 'statement-length' in selected and len(trimmed) > 132:
            code = text[:-len(tokens[-1])].rstrip(' \t\v\f') if tokens[-1].startswith('!') else trimmed
            if len(code) > 132:
                sample = text[:132] + left + text[132:] + right
                yield 'statement-length', Issue(path, number, sample, 'Code exceeds 132 characters')
        if 'line-length' in selected and len(text) > 512:
            sample = text[:512] + left + text[512:] + right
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

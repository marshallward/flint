"""Check the five-stage review against native witnesses and optionally J3/24-007."""
import argparse
from collections import Counter
import csv
from pathlib import Path
import re
import subprocess

ROOT = Path(__file__).resolve().parents[1]
STAGES = ('Recognize', 'Parse', 'Bind', 'Infer', 'Effects')
ANSWERS = ('observed', 'missing', 'contradicted')
# The clause prefix is followed by a sequence number of *at least* two
# digits. In particular C799 precedes C7100 and C1599 precedes C15100.
LAST = {4: 1, 6: 3, 7: 128, 8: 125, 9: 57, 10: 41, 11: 89, 12: 51,
        13: 13, 14: 16, 15: 121, 16: 14, 18: 7}
CONSTRAINTS = [f'C{clause}{i:02d}' for clause, end in LAST.items() for i in range(1, end + 1)]


def inventory(name):
    with (ROOT / 'docs' / name).open(encoding='utf-8', newline='') as stream:
        return list(csv.DictReader(stream))


def draft_links(path, rules, declarations):
    text = path.read_text(encoding='utf-8')
    # A few syntax rules have several alternatives on separately numbered lines.
    if set(re.findall(r'^\s*\d+\s+(R\d{3,})\b', text, re.M)) != rules:
        raise ValueError('draft syntax rules disagree with grammar.csv')
    rows = re.findall(r'^\s*\d+\s+(C\d{3,})\b(?:[ \t]+\((R[\d R]+)\))?', text, re.M)
    if [key for key, _ in rows] != CONSTRAINTS:
        raise ValueError('expected J3/24-007 constraint sequence; use pdftotext -layout')
    # Numbered section headings in the body have a printed line number.
    # The table of contents and inline references are not section starts.
    section = None
    for line in text.splitlines():
        heading = re.match(r'^\s*\d+\s+(8(?:\.\d+)+)\s+[A-Z]', line)
        if heading:
            section = heading[1]
        constraint = re.match(r'^\s*\d+\s+(C8\d+)\b', line)
        if constraint and declarations[constraint[1]]['section'] != section:
            raise ValueError(f'check draft section for {constraint[1]}')
    links = {key: value.split() for key, value in rows}
    referenced = {rule for group in links.values() for rule in group}
    count = sum(bool(group) for group in links.values())
    if count != 415 or len(referenced) != 197 or not referenced <= rules:
        raise ValueError('check constraint headings, including the three rules on C726')
    print(f'{count} constraints explicitly cite {len(referenced)} syntax rules; '
          f'{len(links) - count} have no heading reference')
    return links


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--probe', type=Path, default=ROOT / 'build/test_completeness')
    parser.add_argument('--draft', type=Path, help='optional pdftotext -layout output for J3/24-007')
    parser.add_argument('--constraints', type=Path, help='write a constraint worksheet (requires --draft)')
    args = parser.parse_args()
    if args.constraints and not args.draft:
        parser.error('--constraints requires --draft')
    grammar = inventory('grammar.csv')
    rules = {row['rule'] for row in grammar}
    if len(rules) != 502 or len(grammar) != len(rules):
        raise ValueError('expected 502 distinct syntax rules')
    print(f'{len(rules)} syntax rules; {len(CONSTRAINTS)} constraints; '
          f'{len(inventory("intrinsics.csv"))} intrinsic inventory entries')
    worksheet = inventory('declaration-constraints.csv')
    if [r['constraint'] for r in worksheet] != [c for c in CONSTRAINTS if c.startswith('C8')]:
        raise ValueError('expected C801 through C8125 in declaration review order')
    declarations = {r['constraint']: r for r in worksheet}
    for key, row in declarations.items():
        if None in row or not row['review_question'] or not re.fullmatch(r'8(?:\.\d+)+', row['section']):
            raise ValueError(f'check declaration review question for {key}')
    links = draft_links(args.draft, rules, declarations) if args.draft else None
    rows = inventory('completeness.csv')
    probes = {}
    for row in rows:
        key = row['probe']
        if not key or key in probes or not row['question'] or not row['reference']:
            raise ValueError(f'check review row {key}')
        if row['stage'] not in STAGES or row['implementation'] not in {
                'verified', 'untested', 'partial', 'open', 'unsupported', 'excluded'}:
            raise ValueError(f'check classification for {key}')
        if row['baseline'] not in ANSWERS or (row['implementation'] == 'verified' and row['baseline'] != 'observed'):
            raise ValueError(f'check observation for {key}')
        ids = set(row['grammar'].split())
        if not ids or not ids <= rules:
            raise ValueError(f'check grammar for {key}')
        c = row['constraint']
        if c and (c not in CONSTRAINTS or (links and not set(links[c]) <= ids)):
            raise ValueError(f'check constraint for {key}')
        probes[key] = row

    # A related probe can check just a prerequisite, e.g. a name or
    # declaration attribute. Keep these links distinct from verdicts.
    assignments = {f'C{i}' for i in range(1015, 1042)}
    absent = assignments - {row['constraint'] for row in rows}
    if absent:
        raise ValueError(f'missing assignment review links: {sorted(absent)}')
    print(f'10.2: {len(assignments)} constraints with related probes')
    related = {row['constraint'] for row in rows} & declarations.keys()
    print(f'8: {len(declarations)} constraint questions; {len(related)} constraints with related probes')

    output = subprocess.check_output([args.probe.resolve()], text=True)
    observed = {}
    for line in output.splitlines():
        key, answer = line.split()
        if key in observed or answer not in ANSWERS:
            raise ValueError(f'unexpected probe result: {line}')
        observed[key] = answer
    if observed.keys() != probes.keys():
        raise ValueError(f'unmatched probes: {observed.keys() ^ probes.keys()}')
    for stage in STAGES:
        group = [k for k in probes if probes[k]['stage'] == stage]
        print(f'{stage}: {len(group)} questions')
        for answer in ANSWERS[1:]:
            keys = [k for k in group if observed[k] == answer]
            if keys:
                print(f'  {answer}: {", ".join(keys)}')
    counts = Counter(observed.values())
    print('Probe results: ' + ', '.join(f'{counts[k]} {k}' for k in ANSWERS))
    changed = [key for key in probes if probes[key]['baseline'] != observed[key]]
    if changed:
        raise ValueError(f'review changed observations and update completeness.csv: {changed}')
    if args.constraints:
        with args.constraints.open('w', newline='', encoding='utf-8') as stream:
            writer = csv.writer(stream)
            writer.writerow(['constraint', 'heading_rules', 'related_probes'])
            for key, ids in links.items():
                related = [k for k, row in probes.items() if row['constraint'] == key]
                writer.writerow([key, ' '.join(ids), ' '.join(related)])


if __name__ == '__main__':
    main()

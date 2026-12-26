"""Render focused views of the native source graph with Graphviz."""
from collections import Counter
from html import escape
from pathlib import Path
import subprocess
import sys

from source_graph import closure, scan


def subsystem(path):
    return 'cli' if path == Path('src/main.f90') else path.parent.name


def diagram(path, graph):
    lines = ['digraph flint {', 'rankdir=LR; node [shape=box, fontname="sans"];']
    for source, targets in sorted(graph.items()):
        lines.append(f'"{source.stem}";')
        for target in sorted(targets):
            lines.append(f'"{source.stem}" -> "{target.stem}";')
    lines.append('}')
    subprocess.run(['dot', '-Tsvg', '-o', path], input='\n'.join(lines), text=True, check=True)


def render(graph, folder):
    folder.mkdir(exist_ok=True)
    reach = closure(graph)
    # Drop a direct edge only when another direct dependency also reaches it.
    reduced = {s: ts - set().union(*(reach[t] for t in ts)) for s, ts in graph.items()}
    diagram(folder / 'reduced.svg', reduced)
    groups = sorted(set(map(subsystem, graph)))
    for group in groups:
        members = {s for s in graph if subsystem(s) == group}
        diagram(folder / f'{group}.svg', {s: graph[s] & members for s in members})

    consumers = Counter(t for ts in graph.values() for t in ts)
    weights = Counter((subsystem(s), subsystem(t)) for s, ts in graph.items() for t in ts)
    chains = {}
    for s in reach:  # closure visits dependencies first
        chains[s] = [s] + max((chains[t] for t in sorted(graph[s])), key=len, default=[])
    longest = max(chains.values(), key=len)
    page = folder / 'index.html'
    with page.open('w', encoding='utf-8') as out:
        def write(text):
            print(text, file=out)

        write('''<!doctype html><meta charset="utf-8"><title>Flint dependencies</title>
<style>body{font:16px system-ui;margin:3em;color:#17324d;max-width:70em}
table{border-collapse:collapse;font-variant-numeric:tabular-nums}
td,th{padding:.3em .65em;border:1px solid #ccd8de;text-align:right}
th:first-child{text-align:left} .vertical{writing-mode:vertical-rl}
.internal{background:#eee}.both{background:#ffe3bd}a{color:#076574}</style>
<h1>Flint source dependencies</h1>''')
        write(f'{len(graph)} files · {sum(weights.values())} direct dependencies · '
              f'<a href="reduced.svg">{sum(map(len, reduced.values()))} after transitive reduction</a>')
        write('''<h2>Subsystems</h2>Rows depend on columns. Counts are direct file pairs.
Grey cells are internal; orange means dependencies occur in both directions
between directories. Select a row name for its internal graph. main.f90 belongs to CLI.
<table><tr><th>Consumer ↓</th>''')
        for group in groups:
            write(f'<th class="vertical">{escape(group)}</th>')
        write('</tr>')
        for a in groups:
            write(f'<tr><th><a href="{escape(a)}.svg">{escape(a)}</a></th>')
            for b in groups:
                count = weights[a, b]
                style = 'internal' if a == b else 'both' if count and weights[b, a] else ''
                write(f'<td class="{style}">{count or ""}</td>')
            write('</tr>')
        write(f'</table><h2>One longest chain ({len(longest)} files)</h2>')
        write(' → '.join(escape(s.stem) for s in longest))
        write('''<h2>File coupling</h2>Ordered by direct consumers × direct dependencies.
Layer 1 has no local prerequisites. Reach counts all distinct prerequisites.
<table><tr><th>Source</th><th>Consumers</th><th>Direct</th><th>Reach</th><th>Layer</th></tr>''')
        for s in sorted(graph, key=lambda s: (-consumers[s] * len(graph[s]), s)):
            write(f'<tr><th>{escape(str(s))}</th><td>{consumers[s]}</td><td>{len(graph[s])}</td>'
                  f'<td>{len(reach[s])}</td><td>{len(chains[s])}</td></tr>')
        write('</table>')
    print(page)


if __name__ == '__main__':
    cli = Path(sys.argv[1])
    render(scan(cli), cli.parent / 'source-views')

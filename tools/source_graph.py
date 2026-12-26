"""Check archive boundaries and report coupling from Flint's dependency records."""
from collections import Counter
from graphlib import TopologicalSorter
import json
from pathlib import Path
import subprocess
import sys


def scan(cli):
    command = [cli, 'dependencies', '--json', '--openmp', '-I', cli.parent, 'src/']
    records = json.loads(subprocess.check_output(command))
    graph = {Path(row['path']): set(map(Path, row['dependencies'])) for row in records}
    missing = set(Path('src').rglob('*.f90')) - graph.keys()
    if missing or len({p.name for p in graph}) != len(graph):
        raise ValueError(f'expected unique filenames and complete coverage; missing {missing}')
    return graph


def closure(graph):
    reach = {}
    for source in TopologicalSorter(graph).static_order():
        targets = graph[source]
        reach[source] = targets.union(*(reach[t] for t in targets))
    return reach


def main(cli, *archive):
    graph = scan(cli)
    reach = closure(graph)
    library = set(archive)
    for source, targets in graph.items():
        if source.name in library:
            for target in targets:
                if target.name not in library:
                    raise ValueError(f'frontend depends on CLI: {source} -> {target}')

    output = cli.parent / 'source-graph.dot'
    consumers = Counter(t for targets in graph.values() for t in targets)
    with output.open('w', encoding='utf-8') as out:
        print('digraph flint {', '  rankdir=LR;', '  node [shape=box];', sep='\n', file=out)
        for source, targets in sorted(graph.items()):
            print(f'  "{source}";', file=out)
            for target in sorted(targets):
                print(f'  "{source}" -> "{target}";', file=out)
        print('}', file=out)
    print(f'{output}: {len(graph)} files, {sum(consumers.values())} direct dependencies')
    print('Direct consumers | Transitive dependencies | Source')
    for source, count in consumers.most_common(10):
        print(f'{count:16} | {len(reach[source]):23} | {source}')


if __name__ == '__main__':
    main(Path(sys.argv[1]), *sys.argv[2:])

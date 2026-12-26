"""Map Flint's own Fortran compilation dependencies using its expanded tokens."""
from collections import Counter, defaultdict
from graphlib import TopologicalSorter
import json
from pathlib import Path
import subprocess
import sys


def dependencies(rows, includes=None):
    providers = {}
    imports = defaultdict(set)
    for line in rows:
        row = json.loads(line)
        source = Path(row['driver'])
        if includes is not None and row['path'] != row['driver']:
            includes[source].add(Path(row['path']))
        names = imports[source]
        kind = row['kind']
        if kind not in ('module', 'submodule', 'use'):
            continue
        tokens = [t.lower() for t in row['tokens']]
        if kind == 'use':
            # USE [[, module-nature] ::] module-name
            if tokens[1:3] != [',', 'intrinsic']:
                names.add(tokens[{',': 4, '::': 2}.get(tokens[1], 1)])
            continue
        if kind == 'module':
            name = tokens[1]
        else:
            end = tokens.index(')')
            names.add(''.join(tokens[2:end]))
            name = tokens[2] + ':' + tokens[end + 1]
        if name in providers:
            raise ValueError(f'duplicate module {name}: {source}, {providers[name]}')
        providers[name] = source

    graph = {}
    for source, names in imports.items():
        names -= {'iso_c_binding', 'iso_fortran_env', 'omp_lib'}
        missing = names - providers.keys()
        if missing:
            raise ValueError(f'{source}: unresolved modules {sorted(missing)}')
        graph[source] = {providers[n] for n in names} - {source}
    return graph


def scan(cli, *, include_dir=None, includes=None):
    command = [cli, 'tag', '--expanded', '--json', '--cpp', '--openmp',
               '-I', include_dir or cli.parent, 'src/']
    with subprocess.Popen(command, stdout=subprocess.PIPE) as proc:
        graph = dependencies(proc.stdout, includes)
    if proc.returncode:
        raise SystemExit(proc.returncode)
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

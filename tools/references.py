"""On-demand binding walks over the physical source index."""
from collections import defaultdict
from functools import cached_property
from weakref import proxy


def words(source, number):
    return [t.lower() for t in source.tokens(number)]


def use_list(tokens):
    """Yield module, local, remote, remote token index and alias flag."""
    module = tokens.index('::') + 1 if '::' in tokens else 1
    if module >= len(tokens) or 'intrinsic' in tokens[:module]:
        return
    i = module + 1
    if tokens[i:i+3] == [',', 'only', ':']:
        i += 3
    elif tokens[i:i+1] == [',']:
        i += 1
    while i < len(tokens):
        end = tokens.index(',', i) if ',' in tokens[i:] else len(tokens)
        item = tokens[i:end]
        if len(item) == 1 or (len(item) == 3 and item[1] == '=>'):
            yield tokens[module], item[0], item[-1], end-1, len(item) == 3
        i = end+1


class Bindings:
    def __init__(self, project):
        self.project = proxy(project)
        self.exclusions = {}

    def excluded(self, source):
        """Do not infer variable bindings in separate or unsupported scopes."""
        if source not in self.exclusions:
            skipped = set()
            stack = []
            for n, start in enumerate(source.statements[:-1]):
                first = source.data[source.lo[start]:source.hi[start]].lower()
                if stack:
                    skipped.add(n)
                if first not in (b'type', b'interface', b'abstract', b'block', b'associate',
                                 b'select', b'end', b'endtype', b'endinterface', b'endblock',
                                 b'endassociate', b'endselect'):
                    continue
                tokens = words(source, n)
                if tokens[0] == 'abstract':
                    tokens = tokens[1:]
                if not tokens:
                    continue
                if stack and (tokens[:2] == ['end', stack[-1]] or tokens[0] == 'end'+stack[-1]):
                    stack.pop()
                elif (tokens[0] in ('interface', 'block', 'associate')
                      or tokens[:2] in (['select', 'type'], ['select', 'rank'])
                      or (tokens[0] == 'type' and tokens[1:2] not in (['('], ['is']))):
                    if tokens[1:2] != ['=']:
                        stack.append(tokens[0])
                        skipped.add(n)
            self.exclusions[source] = skipped
        return self.exclusions[source]

    @staticmethod
    def owner(hit):
        return next((u for u in reversed(hit.source.units) if u.contains(hit)), None)

    @cached_property
    def imports(self):
        result = defaultdict(list)
        for hit in self.project.names('use'):
            s, n = hit.source, hit.statement
            if s.statements[n] != hit.index:
                continue
            for module, local, remote, index, alias in use_list(words(s, n)):
                result[module, remote].append((local, type(hit)(s, hit.index+index), alias))
        return result

    def references(self, declaration, *, follow_aliases=True):
        root = self.owner(declaration)
        if (root is None or declaration.source not in self.project.sources
                or declaration.entity is None or declaration.statement in self.excluded(root.source)):
            raise ValueError('Expected a visible variable declaration in a supported scope')
        if root.kind == 'module' and sum(u.name.lower() == root.name.lower()
                                         for u in self.project.modules) != 1:
            raise ValueError('Ambiguous module name')
        yield from self.walk(root, declaration.spelling.lower(), declaration)
        if root.kind != 'module':
            return
        for local, remote, alias in self.imports[root.name.lower(), declaration.spelling.lower()]:
            owner = self.owner(remote)
            if owner is None or remote.statement in self.excluded(remote.source):
                continue
            yield remote
            if alias and not follow_aliases:
                continue
            yield from self.walk(owner, local, None)

    def walk(self, root, name, declaration):
        """A local binding shadows its host throughout the whole child unit."""
        source = root.source
        excluded = self.excluded(source)
        hits = []
        shadows = set()
        for hit in self.project.names(name, within=root):
            n = hit.statement
            if n in excluded or hit == declaration:
                continue
            a, b = source.statements[n:n+2]
            i = hit.index-a
            tokens = words(source, n)
            previous = tokens[i-1] if i else None
            following = tokens[i+1] if hit.index+1 < b else None
            if previous == '%':
                continue
            if tokens[0] == 'use':
                if any(local == name for _, local, _, _, _ in use_list(tokens)):
                    owner = self.owner(hit)
                    if owner != root:
                        shadows.add(owner)
                continue
            if source.candidates[n] and hit.entity is not None:
                shadows.add(self.owner(hit))
                continue
            if tokens[0] == 'end' or previous in ('subroutine', 'function', 'module', 'call'):
                continue
            if tokens[:2] in (['type', '('], ['class', '('], ['procedure', '(']) and i == 2:
                continue
            if following == '=' and previous in ('(', ','):
                # Named arguments and I/O specifiers have a separate namespace.
                if '(' in tokens[:i]:
                    continue
            if i == 0 and following not in ('=', '=>', '%', '('):
                continue
            offset = source.lo[hit.index]
            env = next(k for k in reversed(source.environments) if k <= offset)
            macros, functions = source.environments[env]
            if hit.spelling in macros or (following == '(' and hit.spelling in functions):
                continue
            hits.append(hit)
        for hit in hits:
            if not any(unit.contains(hit) for unit in shadows):
                yield hit

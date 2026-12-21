"""flint Unit class

:copyright: Copyright 2021 Marshall Ward, see AUTHORS for details.
:license: Apache License, Version 2.0, see LICENSE for details.
"""
import itertools

from flint.calls import get_callable_symbols
from flint.bindings import parse_bindings
from flint.construct import Construct
from flint.declarations import parse_declaration
from flint.document import is_docstring, is_docgroup, docstrip, groupstrip, Document
from flint.interface import Interface
from flint.intrinsics import intrinsic_fns
from flint.statement import Statement
from flint.variable import Variable
from flint.token import semantic_tokens


class Unit(object):
    unit_types = [
        'program',
        'function',
        'subroutine',
        'module',
        'submodule',
        'block',
        # XXX: Currently `type` shares enough with program units to justify its
        # presence here.  But it should not be here.
        'type',
    ]
    _unit_type_names = frozenset(unit_types)

    # access-spec
    access_specs = [
        'public',
        'private',
    ]

    # attr-spec
    attribute_specs = access_specs + [
        'allocatable',
        'asynchronous',
        'codimension',
        'contiguous',
        'dimension',
        'external',
        'intent',
        'intrinsic',
        'namelist',     # NOTE: Not an attribute...
        # language-binding-spec
        'optional',
        'pointer',
        'protected',
        'save',
        'target',
        'value',
        'volatile',
        # Deprecated
        'common',
        'equivalence',
    ]

    declaration_types = Variable.intrinsic_types + attribute_specs + [
        'class',
        'type',
        'enum',         # ENUM, BIND(C)
        'generic',
        'interface',
        'abstract',
        'parameter',
        'procedure',
        'data',
        'format',
        'entry',
    ]

    unit_prefix = Variable.intrinsic_types + [
        'type', 'class', 'module',
        'elemental',
        'impure',
        'non_recursive',
        'pure',
        'recursive',
    ]
    _unit_statement_starters = frozenset(unit_types + unit_prefix)

    def __init__(self):
        self.name = None
        self.utype = None

        self.subprograms = []
        self.variables = []
        self.interfaces = []
        self.derived_types = []
        self.bindings = []
        self.namelists = {}

        # Call tree properties
        self.used_modules = set()
        self.callees = set()

        self.doc = Document()
        # XXX: Does this need to be here?
        #   This could be tracked inside Document and provided by docstrip()
        self.grp_docstr = None

        # Testing
        self.statements = []

    @staticmethod
    def header_index(stmt):
        """Locate a unit keyword outside a procedure's return-type selector."""
        start = getattr(stmt, 'code_index', 0)
        if start:
            index = Unit.header_index(stmt[start:])
            return None if index is None else start + index
        if not stmt or stmt[0] not in Unit._unit_statement_starters:
            return None
        if getattr(stmt, 'kind', None) == 'assignment':
            return None
        if len(stmt) > 1 and stmt[1] in ('=', '=>', '%'):
            return None
        # Fortran keywords can also be unit names. Do not interpret a module
        # or derived type named FUNCTION as a procedure prefix.
        if stmt[0] in ('module', 'program') and len(stmt) == 2:
            return 0
        if stmt[0] == 'type' and stmt[1:2] not in (['('], ['is']):
            return 0
        depth = 0
        for index, token in enumerate(stmt):
            if token == '(':
                depth += 1
            elif token == ')':
                depth -= 1
            elif depth == 0:
                if token in ('::', '=', '=>', '%'):
                    break
                if token in ('function', 'subroutine'):
                    if index + 1 < len(stmt) and getattr(stmt[index + 1], 'is_name', False):
                        return index
                    return None
        if stmt[0] not in Unit._unit_type_names:
            return None
        if stmt[0] == 'type' and stmt[1:2] in (['('], ['is']):
            return None
        if stmt[0] == 'module' and stmt[1:2] == ['procedure']:
            return None
        return 0

    @staticmethod
    def statement(stmt):
        return Unit.header_index(stmt) is not None

    def walk(self, *, include_interfaces=True):
        """Yield this scope and nested types/procedures, including interface bodies.

        Interface bodies remain distinct from executable subprograms. Set
        include_interfaces=False for analyses that only want implementations.
        """
        yield self
        for child in (*self.derived_types, *self.subprograms):
            yield from child.walk(include_interfaces=include_interfaces)
        if include_interfaces:
            for interface in self.interfaces:
                for body in interface.subprograms:
                    yield from body.walk(include_interfaces=True)

    def end_statement(self, stmt):
        assert self.utype

        # A statement label prefixes the END statement; it is not part of
        # its closing specification. Keep the original statement for rendering.
        stmt = stmt.code_tokens

        # TODO: Very similar to construct... can I merge somehow?
        if stmt[0].startswith('end'):
            if len(stmt) == 1 and stmt[0] in ('end', 'end' + self.utype):
                return True
            elif len(stmt) >= 2 and (stmt[0], stmt[1]) == ('end', self.utype):
                return True
            else:
                return False

    def parse(self, statements, graph=None, *, _defer_calls=False):
        """Parse the statements of a program unit.

        Program units are generally very similar, but we leave it undefined
        here due to some slight differences.
        """
        self.parse_header(statements.current_line)
        self.parse_specification(statements)
        self.parse_execution(statements)
        if self.utype == 'type' and statements.current_line.code_tokens == ['contains']:
            self.parse_binding_part(statements)
        else:
            self.parse_subprogram(statements, graph=graph)

        if not _defer_calls:
            self.refresh_call_tree(graph=graph)

        # Finalisation
        stmt = statements.current_line
        stmt.tag = self.utype[0].upper()
        self.statements.append(stmt)

        self.doc.footer = docstrip(
            statements.current_line[0].head,
            oneline=False
        )

    def parse_header(self, stmt):
        """Parse the name of the program unit, if present.

        Each program unit has a different header format, so this method must be
        overridden by each subclass.
        """
        utype_idx = Unit.header_index(stmt)
        if utype_idx is not None:
            self.utype = stmt[utype_idx]
        else:
            # Assume anonymous main
            self.utype = 'program'
            utype_idx = None
            # TODO: But now we need to re-parse stmt??

        self.doc.header = docstrip(stmt[0].head)
        self.doc.docstring = docstrip(stmt[-1].tail)
        self.doc.statement = stmt

        # TODO: A safer approach may be to formally parse the first non-unit
        # type as a variable type.  A temporary step is to split the
        # declaration into its (potential) output type and the rest.
        # But for now we just grab the name and ignore the rest.
        # TODO: Could also be that `function` is the only one that is not
        # the first character...

        if utype_idx is not None:
            # An object macro may leave a source-only anchor before the
            # actual name. Use the same semantic spelling as the signature.
            header = semantic_tokens(stmt[utype_idx + 1:])
            self.name = next(header, None)
            if self.name == '::':
                self.name = next(header, None)
        else:
            self.name = None

        stmt.tag = self.utype[0].upper()
        self.statements.append(stmt)

    # Specification

    def parse_binding_part(self, statements):
        """Parse type associations separately from components and procedures."""
        contains = statements.current_line
        contains.tag = 'd'
        self.statements.append(contains)
        default_public = True  # Independent of the component-part PRIVATE.
        group = ''
        for stmt in statements:
            if self.end_statement(stmt):
                break
            if list(semantic_tokens(stmt)) == ['private']:
                default_public = False
            if is_docstring(stmt[0].head) and is_docgroup(stmt[0].head):
                group = groupstrip(stmt[0].head)
            bindings = parse_bindings(stmt, default_public=default_public)
            for binding in bindings:
                binding.group_description = group
            self.bindings.extend(bindings)
            if is_docstring(stmt[-1].tail) and is_docgroup(stmt[-1].tail):
                group = ''
            stmt.tag = 'd' if bindings or stmt[0] == 'private' else 'X'
            self.statements.append(stmt)

    def parse_specification(self, statements):
        """Parse the specification-part of a program-unit

        [use-stmt]
          [import-stmt]
          [implicit-part]
          [declaration-construct]
        """
        # TODO: `use`, `implicit`, and declarations must appear in that order.
        #       This loop does not check order.
        for stmt in statements:
            first = stmt[stmt.code_index]
            if stmt.kind == 'assignment':
                break
            elif first == 'use':
                self.parse_use_stmt(stmt)
            elif first == 'import':
                self.parse_import_stmt(stmt)
            elif first == 'implicit':
                # TODO: PARAMETER, FORMAT, ENTRY
                self.parse_implicit_stmt(stmt)
            elif first in Unit.declaration_types:
                self.parse_declaration_construct(statements, stmt)
            else:
                break

    def parse_use_stmt(self, stmt):
        """Parse a use-stmt from the grammar

        * USE [[, module-nature] ::] module-name [, rename-list]
        * USE [[, module-nature] ::] module-name, ONLY : [only-list]
        """
        idx = stmt.code_index + 1
        if stmt[idx] == ',':
            idx = idx + 2
        if stmt[idx] == '::':
            idx = idx + 1

        self.used_modules.add(stmt[idx])

        stmt.tag = 'U'
        self.statements.append(stmt)

    def parse_import_stmt(self, stmt):
        stmt.tag = 'i'
        self.statements.append(stmt)

    def parse_implicit_stmt(self, stmt):
        stmt.tag = 'I'
        self.statements.append(stmt)

    def parse_declaration_construct(self, statements, stmt):
        words = stmt.code_tokens
        if words[0] == 'interface' or (
                words[:2] == ['abstract', 'interface']
        ):
            block = Interface()
            block.parse(statements)
            self.interfaces.append(block)
            self.statements.extend(block.statements)

        elif words[0] == 'enum':
            # ENUM, BIND(C) is an unnamed declaration construct, not a
            # program unit or derived type. Retain its source without inventing
            # a nested scope; enumerator symbols are not yet modeled.
            stmt.tag = 'D'
            self.statements.append(stmt)
            for enum_stmt in statements:
                enum_stmt.tag = 'd'
                self.statements.append(enum_stmt)
                if enum_stmt.code_tokens in (['end', 'enum'], ['endenum']):
                    break

        # TODO: Parse out type
        elif words[0] == 'type' and words[1] != '(':
            dtype = Unit()
            dtype.parse(statements)

            # TODO: I think this is OK, since these are never defined as
            #   comma-separated lists, but need to check into this
            dtype.name = stmt[-1]
            self.derived_types.append(dtype)
            self.statements.extend(dtype.statements)

        elif words[0] in Unit.access_specs:
            stmt.tag = 'd'
            self.statements.append(stmt)

        # Placeholder
        elif words[0] == 'data':
            stmt.tag = 'd'
            self.statements.append(stmt)

        # Placeholder
        elif words[0] == 'parameter':
            stmt.tag = 'p'
            self.statements.append(stmt)

        else:
            declaration = parse_declaration(stmt.tokens, start=stmt.code_index)
            if declaration is not None:
                self.parse_standard_declaration(stmt, declaration)
                return
            stmt_vars = []
            tokens = iter(words)

            tok = next(tokens)

            # Check for any group tokens
            if (is_docstring(tok.head) and is_docgroup(tok.head)):
                self.grp_docstr = groupstrip(tok.head)

            if tok in Variable.intrinsic_types:
                vtype = tok
            elif tok in ('type', 'class'):
                assert next(tokens) == '('
                vtype = next(tokens)
                assert next(tokens) == ')'
            elif tok == 'namelist':
                self.parse_namelist(stmt)
                return
            else:
                # Unhandled
                stmt.tag = 'X'
                self.statements.append(stmt)
                return

            # Character length parsing
            tok = next(tokens)
            if vtype == 'character':
                if tok == '*':
                    tok = next(tokens)

            # Kind (or len) statement
            if tok == '(':
                while tok != ')':
                    tok = next(tokens)
                tok = next(tokens)

            # Attributes

            # Set defaults
            var_intent = None
            dimension = None

            remainder = [tok] + list(tokens)
            if '::' in remainder:
                split = remainder.index('::')
                prefix = remainder[:split]
                declarators = remainder[split + 1:]
                var_intent, dimension = self.parse_declaration_attributes(
                    prefix,
                    var_intent,
                    dimension,
                )
                tokens = iter(declarators[1:])
                tok = declarators[0]
            else:
                tokens = iter(remainder)
                tok = next(tokens)

                while tok == ',':
                    tok = next(tokens)
                    attr = tok

                    if attr == 'intent':
                        tok = next(tokens)
                        assert tok == '('
                        var_intent = next(tokens)
                        assert var_intent in ('in', 'out', 'inout')
                        tok = next(tokens)

                        # Fortran permits a space between `inout`, so check the
                        # next token.  (NOTE: `out in` is not allowed!)
                        if var_intent == 'in' and tok == 'out':
                            var_intent += tok
                            tok = next(tokens)

                        assert tok == ')'

                    # TODO: We mostly skip over this information
                    elif attr == 'dimension':
                        tok = next(tokens)
                        assert tok == '('
                        dimension = Variable.dimension_from_tokens(tokens)

                    tok = next(tokens)

            var = Variable.from_token(tok, vtype, var_intent, dimension, stmt)

            # First doc attempt: After the variable name
            #   Also, attempt to apply the group docstring if it's been set
            if is_docstring(tok.tail) and not is_docgroup(tok.tail):
                var.doc.docstring = docstrip(tok.tail)
            elif self.grp_docstr:
                var.doc.docstring = self.grp_docstr

            stmt_vars.append(var)

            for tok in tokens:
                if tok == '(':
                    # while tok != ')':
                    #    tok = next(tokens)
                    stmt_vars[-1].dimension = Variable.dimension_from_tokens(
                        tokens
                    )

                # Skip over potential array assignments
                if tok == '(/':
                    while tok != '/)':
                        tok = next(tokens)

                # Second doc attempt: After the index right parenthesis
                if is_docstring(tok.tail) and not is_docgroup(tok.tail):
                    stmt_vars[-1].doc.docstring = docstrip(tok.tail)
                elif self.grp_docstr:
                    var.doc.docstring = self.grp_docstr

                if tok == ',':
                    # Third doc attempt: After the comma
                    # XXX: Can this one be removed?
                    if is_docstring(tok.tail) and not is_docgroup(tok.tail):
                        stmt_vars[-1].doc.docstring = docstrip(tok.tail)
                    elif self.grp_docstr:
                        var.doc.docstring = self.grp_docstr

                    tok = next(tokens)

                    var = Variable.from_token(
                        tok, vtype, var_intent, dimension, stmt
                    )

                    if is_docstring(tok.tail):
                        var.doc.docstring = docstrip(tok.tail)

                    stmt_vars.append(var)

            # Retroactively apply docstrings to any comma-separated variables
            for variable in stmt_vars:
                variable.doc.group_description = self.grp_docstr or ''
            stmt_docstring = stmt_vars[-1].doc.docstring
            for svar in stmt_vars[:-1]:
                if stmt_docstring and not svar.doc.docstring:
                    svar.doc.docstring = stmt_docstring

            # Clear the group docstring
            if is_docstring(stmt[-1].tail) and is_docgroup(stmt[-1].tail):
                self.grp_docstr = None

            # Transfer variablest to the AST
            self.variables.extend(stmt_vars)

            stmt.tag = 'D'
            self.statements.append(stmt)

    def parse_standard_declaration(self, stmt, declaration):
        """Extract variables from grammar spans without scanning initializers."""
        type_start, type_end = declaration.type_spec
        vtype = Variable.declared_type(stmt[type_start:type_end])
        attributes = [tuple(semantic_tokens(stmt[start:end])) for start, end in declaration.attributes]
        intent = None
        dimension = None
        for attribute in attributes:
            if attribute[0] == 'intent':
                intent = ''.join(str(token) for token in attribute[2:-1])
            elif attribute[0] == 'dimension':
                dimension = Variable.dimension_from_tokens(iter(attribute[2:]))
        if is_docstring(stmt[0].head) and is_docgroup(stmt[0].head):
            self.grp_docstr = groupstrip(stmt[0].head)
        stmt_vars = []
        for start, end in declaration.entities:
            rank = dimension
            entity_tokens = iter(semantic_tokens(stmt[start:end]))
            next(entity_tokens)  # Name token.
            if next(entity_tokens, None) == '(':
                rank = Variable.dimension_from_tokens(entity_tokens)
            var = Variable.from_token(stmt[start], vtype, intent, rank, stmt)
            var.attributes = attributes.copy()
            # Preserve the legacy docstring interface. Detailed comment evidence
            # is available separately through Variable.documentation on demand.
            comments = [item for token in stmt[start:end] for item in token.tail]
            if end < len(stmt) and stmt[end] == ',':
                comments.extend(stmt[end].tail)
            if is_docstring(comments) and not is_docgroup(comments):
                var.doc.docstring = docstrip(comments)
            elif self.grp_docstr:
                var.doc.docstring = self.grp_docstr
            stmt_vars.append(var)
        # Keep the historical docstring interface for existing documentation
        # clients; the documentation property exposes precise source evidence.
        for variable in stmt_vars:
            variable.doc.group_description = self.grp_docstr or ''
        shared_docstring = stmt_vars[-1].doc.docstring
        for variable in stmt_vars[:-1]:
            if shared_docstring and not variable.doc.docstring:
                variable.doc.docstring = shared_docstring
        self.variables.extend(stmt_vars)
        if is_docstring(stmt[-1].tail) and is_docgroup(stmt[-1].tail):
            self.grp_docstr = None
        stmt.tag = 'D'
        self.statements.append(stmt)

    def parse_declaration_attributes(self, tokens, var_intent=None, dimension=None):
        """Parse known declaration attributes before ``::``.

        Unknown tokens are tolerated as attribute/specifier syntax.  This is
        useful for preprocessor-driven declarations such as MOM6's
        ``real ALLOCABLE_, dimension(...) :: x``.
        """
        index = 0
        while index < len(tokens):
            token = tokens[index]
            if token == 'intent' and index + 1 < len(tokens):
                if tokens[index + 1] == '(':
                    index += 2
                    if index < len(tokens):
                        var_intent = tokens[index]
                        if var_intent == 'in' and index + 1 < len(tokens):
                            if tokens[index + 1] == 'out':
                                var_intent += tokens[index + 1]
                                index += 1
                    while index < len(tokens) and tokens[index] != ')':
                        index += 1
            elif token == 'dimension' and index + 1 < len(tokens):
                if tokens[index + 1] == '(':
                    dimension = Variable.dimension_from_tokens(
                        iter(tokens[index + 2:])
                    )
                    index += 1
                    depth = 1
                    while index + 1 < len(tokens) and depth > 0:
                        index += 1
                        if tokens[index] == '(':
                            depth += 1
                        elif tokens[index] == ')':
                            depth -= 1
            index += 1
        return var_intent, dimension

    def parse_namelist(self, stmt):
        words = stmt.code_tokens
        assert words[0] == 'namelist'
        tokens = iter(words[1:])

        tok = next(tokens)
        while tok:
            assert tok == '/'
            # TODO: Validate group name
            nml_group = next(tokens)
            members = self.namelists.setdefault(nml_group, [])
            assert next(tokens) == '/'

            tok = next(tokens)
            while tok and tok != '/':
                # TODO: Validate object name
                members.append(tok)
                tok = next(tokens, None)
                assert tok in (',', '/', None)
                if tok == ',':
                    tok = next(tokens)

        stmt.tag = 'N'
        self.statements.append(stmt)

    def refresh_call_tree(self, host_variables=(), *, graph=None, host_imports=()):
        """Analyze contained scopes after all sibling declarations are known."""
        imports = set(host_imports)
        visible_variables = self.refresh_callees(host_variables, imports=imports)
        self.callees.difference_update(name for name in intrinsic_fns if name not in imports)
        if graph is not None:
            for name in self.callees:
                graph.setdefault(name, set()).add(self.name)
        for child in self.subprograms:
            child.refresh_call_tree(visible_variables, graph=graph, host_imports=imports)

    def refresh_callees(self, host_variables=(), *, imports=None):
        """Collect calls from this scope's executable statements only."""
        local_variables, declared_procedures = set(), set()
        for variable in self.variables:
            name = variable.name.lower()
            attributes = getattr(variable, 'attributes', ())
            if (getattr(variable, 'type', None) == 'procedure'
                    or any(attr[0] in ('external', 'intrinsic') for attr in attributes)):
                declared_procedures.add(name)
            else:
                local_variables.add(name)
        local_procedures = {child.name.lower() for child in (*self.subprograms, *self.interfaces)
                            if child.name is not None}
        local_procedures.update(declared_procedures)
        if self.utype in ('function', 'subroutine') and self.name is not None:
            local_procedures.add(self.name.lower())
        variable_names = (set(host_variables) - local_procedures) | local_variables
        # The source stream includes nested scopes for rendering. Their calls
        # and local variables belong to those scopes, not to their container.
        # Track boundaries rather than indexing every nested statement.
        nested_ends = {
            id(child.statements[0]): child.statements[-1]
            for child in (*self.subprograms, *self.derived_types, *self.interfaces)
            if child.statements
        }
        nested_end = None
        self.callees.clear()
        for stmt in self.statements:
            if nested_end is None:
                nested_end = nested_ends.get(id(stmt))
            if nested_end is not None:
                if stmt is nested_end:
                    nested_end = None
                continue
            if stmt[0] == 'use':
                # Explicit imports introduce local names that can shadow host
                # arrays. Their remote type requires cross-module resolution.
                words = [token[:] for token in semantic_tokens(stmt)]
                start = words.index('::') + 1 if '::' in words else 1
                rest = words[start + 1:]
                only = rest[:3] == [',', 'only', ':']
                rest = rest[3:] if only else rest[1:]
                group = []
                for word in [*rest, ',']:
                    if word == ',':
                        if group and (only or '=>' in group) and group[0].isidentifier():
                            if imports is not None and 'intrinsic' not in words[:start]:
                                imports.add(group[0])
                            if group[0] not in local_variables:
                                variable_names.discard(group[0])
                        group = []
                    else:
                        group.append(word)
            elif stmt[0] in ('external', 'intrinsic'):
                # Procedure declarations bind callable names, not data objects.
                for token in stmt[1:]:
                    if token.isidentifier():
                        variable_names.discard(token.lower())
            if stmt.kind == 'declaration' or stmt.tag in ('D', 'd', 'U', 'I', 'i'):
                continue
            if self.end_statement(stmt) or Unit.statement(stmt):
                continue
            self.callees.update(get_callable_symbols(
                stmt, self.variables, variable_names=variable_names,
            ))
        return variable_names

    # Execution

    def parse_execution(self, statements):
        stmt = statements.current_line

        # Gather up any callable symbols
        self.callees.update(get_callable_symbols(stmt, self.variables))

        # First parse the statement which terminated specification
        # TODO: How to merge with iteration below? Lookahead in parse_spec()?
        if Construct.construct_stmt(stmt):
            cons = Construct(self)
            cons.parse(statements)
            self.statements.extend(cons.statements)
        elif self.end_statement(stmt) or stmt.code_tokens == ['contains']:
            return
        else:
            # Unhandled
            stmt.tag = 'E'
            self.statements.append(stmt)

        # Now iterate over the rest of the statements
        for stmt in statements:
            self.callees.update(get_callable_symbols(stmt, self.variables))

            # Execution constructs
            if Construct.construct_stmt(stmt):
                cons = Construct(self)
                cons.parse(statements)
                self.statements.extend(cons.statements)
            elif self.end_statement(stmt) or stmt.code_tokens == ['contains']:
                # TODO: Use return?
                break
            else:
                # Unhandled
                stmt.tag = 'E'
                self.statements.append(stmt)

    def parse_subprogram(self, statements, graph=None):
        stmt = statements.current_line

        # XXX: This is an odd code block.  It mostly checks the following:
        #  1. Am I new subprogram?  Launch a new parser
        #  2. Am I the end statement for the parent Unit?  Exit immediately
        #  3. Otherwise keep going.
        #
        # In practice, I think 1 can never happen, and 3 is always 'contains'.
        # So the logic here seems very flawed.
        # But it hasn't yet caused any problems, so I leave it for now.
        #
        # (Historical note: When interfaces were piggybacking off of Unit,
        # this may have made more sense.  But that is no longer the case.)
        if Unit.statement(stmt):
            subprog = Unit()
            subprog.parse(statements, _defer_calls=True)
            self.subprograms.append(subprog)
            self.statements.extend(subprog.statements)
        elif self.end_statement(stmt):
            return
        else:
            self.callees.update(get_callable_symbols(stmt, self.variables))
            stmt.tag = self.utype[0].upper()
            self.statements.append(stmt)

        for stmt in statements:
            if Unit.statement(stmt):
                subprog = Unit()
                subprog.parse(statements, _defer_calls=True)
                self.subprograms.append(subprog)
                self.statements.extend(subprog.statements)
            elif self.end_statement(stmt):
                # TODO: Use return?
                break
            else:
                self.callees.update(
                    get_callable_symbols(stmt, self.variables)
                )
                stmt.tag = 'X'
                self.statements.append(stmt)

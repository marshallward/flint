"""flint Variable class

:copyright: Copyright 2021 Marshall Ward, see AUTHORS for details.
:license: Apache License, Version 2.0, see LICENSE for details.
"""
from flint.document import Document
from flint.declarations import declared_entities
from flint.documentation import _declaration_documentation, entity_comments
from flint.locations import statement_locations
from flint.token import semantic_tokens


class Variable(object):

    intrinsic_types = [
        'integer',
        'real',
        'double',   # double precision
        'complex',
        'character',
        'logical',
    ]

    def __init__(self, name, vtype):
        self.name = name
        self.type = vtype
        self.intent = None
        self.dimension = None

        self.attributes = []
        self.refs = 0

        self.stmt = None
        self.doc = Document()

    @classmethod
    def from_token(cls, token, vtype, intent=None, dimension=None, stmt=None):
        variable = cls(token, vtype)
        variable.intent = intent
        variable.dimension = dimension
        variable.stmt = stmt
        return variable

    @staticmethod
    def declared_type(tokens):
        """Return the type name used for variable and component lookup."""
        spec = tuple(semantic_tokens(tokens))
        if spec[0] in ('type', 'class'):
            return spec[2]
        return 'real' if spec[0] == 'double' else spec[0]

    @staticmethod
    def dimension_from_tokens(tokens):
        par_count = 1
        rank = 1
        for tok in tokens:
            if tok == '(':
                par_count += 1
            elif tok == ')':
                par_count -= 1
            elif tok == ',' and par_count == 1:
                rank += 1

            if par_count == 0:
                return rank

        return rank

    @property
    def is_procedure(self):
        """Whether this declaration names a procedure rather than a data object."""
        return self.type == 'procedure'

    @property
    def is_pointer(self):
        """Whether the declaration carries an explicit POINTER attribute."""
        return any(attribute[0] == 'pointer' for attribute in self.attributes)

    @property
    def is_array(self):
        return self.dimension is not None

    @property
    def declaration(self):
        """Source entity view, or None for an unsupported declaration.

        Computed on demand so ordinary parsing retains no source-view cache.
        """
        if self.stmt is None:
            return None
        entities = declared_entities(self.stmt)
        if entities is not None:
            return next((entity for entity in entities if entity.name is self.name), None)
        return None

    @property
    def declaration_tokens(self):
        """Tokens of this entity, including shape/initializer, or None."""
        entity = self.declaration
        if entity is None:
            return None
        return tuple(self.stmt[entity.span[0]:entity.span[1]])

    @property
    def location(self):
        """Displayed name-token location, or None if no physical span exists."""
        if self.stmt is not None:
            return next((location for location in statement_locations(self.stmt)
                         if location.token is self.name), None)
        return None

    @property
    def documentation(self):
        """Associated CommentBlocks, or None when association is unsupported.

        Empty means a recognized declaration with no associated comments.
        Documentation validity and conflicting blocks remain caller policy.
        """
        if self.stmt is None:
            return None
        entities, blocks = _declaration_documentation(self.stmt)
        if entities is None:
            return None
        entity = next((entity for entity in entities if entity.name is self.name), None)
        if entity is None:
            return None
        return entity_comments(entity, blocks)

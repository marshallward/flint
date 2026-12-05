"""flint Submodule class

:copyright: Copyright 2021 Marshall Ward, see AUTHORS for details.
:license: Apache License, Version 2.0, see LICENSE for details.
"""
from flint.units.unit import Unit
from flint.syntax import is_name


class Submodule(Unit):
    # Placeholder class for now
    def __init__(self):
        super(Submodule, self).__init__()

    def parse_header(self, stmt):
        super().parse_header(stmt)
        self.name = stmt[stmt.index(')') + 1]


def is_submodule(line):
    """Return True if the line is a valid submodule statement."""
    if len(line) not in (5, 7):
        return False

    if (line[0], line[1]) != ('submodule', '('):
        return False

    if not is_name(line[2]) or line[-2] != ')' or not is_name(line[-1]):
        return False

    if len(line) == 7 and (line[3] != ':' or not is_name(line[4])):
        return False

    return True

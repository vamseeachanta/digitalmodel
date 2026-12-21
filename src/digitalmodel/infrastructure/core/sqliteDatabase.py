"""The same module as ``digitalmodel.infrastructure.persistence.sqliteDatabase``.

This path stays importable for existing callers; the code lives in one place.
"""

import sys

from digitalmodel.infrastructure.persistence import sqliteDatabase

sys.modules[__name__] = sqliteDatabase

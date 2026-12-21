"""The same module as ``digitalmodel.infrastructure.persistence.database_manager``.

This path stays importable for existing callers; the code lives in one place.
"""

import sys

from digitalmodel.infrastructure.persistence import database_manager

sys.modules[__name__] = database_manager

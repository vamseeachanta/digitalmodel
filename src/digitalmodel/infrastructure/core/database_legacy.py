"""The same module as ``digitalmodel.infrastructure.persistence.database_legacy``.

This path stays importable for existing callers; the code lives in one place.
"""

import sys

from digitalmodel.infrastructure.persistence import database_legacy

sys.modules[__name__] = database_legacy
